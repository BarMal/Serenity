package com.serenity.perf

import com.serenity.rope.Balance
import com.serenity.state.manager.{MenuBarCatalog, MenuBarMouseHitTesting, Model}
import com.serenity.state.models.{AppState, ContextMenuAction, ContextMenuChain, MenuBarState}
import com.serenity.state.undo.UndoState
import com.serenity.ui.layout.ViewportSize

/** Opening the in-app menu bar's first menu: every title's menu resolved, its rows built and the first placed under its
  * title, which a click on a title does before the frame that shows it. Then opening a submenu from it: the File menu's
  * Session, beside its row, which Right or the pointer resting on that row does.
  */
private[perf] object MenuBarBenchmarks:

  given Balance = Balance.default

  private lazy val catalog = MenuBarCatalog.forThisOs

  private lazy val closed: AppState =
    val base = AppState.initial
    base.copy(runtime =
      base.runtime.copy(
        viewportSize = Some(ViewportSize(160, 48)),
        menuBar = MenuBarState(MenuBarState.Presence.Always, titles = catalog.titles(base))
      )
    )

  private def open(): AppState =
    MenuBarMouseHitTesting.opened(closed, 0, catalog.menusOf(Model(closed, UndoState())))

  private lazy val onSession: AppState =
    val opened = open()
    val row = ContextMenuChain
      .of(opened)
      .lastOption
      .flatMap((_, menu) =>
        menu.items.indexWhere(item =>
          item.label == "Session" && (item.action match
            case ContextMenuAction.Open(_) => true
            case _                         => false)
        ) match
          case -1    => None
          case found => Some(found)
      )
      .getOrElse(throw new IllegalStateException("the File menu has no Session submenu"))
    ContextMenuChain.updatedLeaf(opened)(_.withSelectedIndex(row))

  private def openSubmenu(): Option[AppState] = ContextMenuChain.openedFromLeaf(onSession)

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    List(
      BenchmarkRunner.Benchmark(
        "state.menu_bar.open_first_menu",
        3,
        12,
        () => assert(open().contextMenuSurface.isDefined, "opening the first menu showed no menu"),
        () => open()
      ),
      BenchmarkRunner.Benchmark(
        "state.menu_bar.open_submenu",
        3,
        12,
        () => assert(openSubmenu().exists(ContextMenuChain.of(_).size == 2), "opening Session showed no submenu"),
        () => openSubmenu()
      )
    )
