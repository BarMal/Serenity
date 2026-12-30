package com.serenity.perf

import com.serenity.rope.Balance
import com.serenity.state.manager.{MenuBarCatalog, MenuBarMouseHitTesting, Model}
import com.serenity.state.models.{AppState, MenuBarState}
import com.serenity.state.undo.UndoState
import com.serenity.ui.layout.ViewportSize

/** Opening the in-app menu bar's first menu: every title's menu resolved, its rows built and the first placed under its
  * title, which a click on a title does before the frame that shows it.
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

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    List(
      BenchmarkRunner.Benchmark(
        "state.menu_bar.open_first_menu",
        3,
        12,
        () => assert(open().contextMenuSurface.isDefined, "opening the first menu showed no menu"),
        () => open()
      )
    )
