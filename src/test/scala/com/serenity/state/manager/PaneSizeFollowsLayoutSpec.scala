package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.DockedPanelFixtures.{dock, expand}
import com.serenity.config.{AppConfig, TabStripMode, WrapColumn}
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.{LayoutEngine, PanelContent, PanelPosition, ViewportSize}
import com.serenity.{TestTemp, setBufferForPane}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** The size each pane's viewport records, after everything but a setting or the window that changes the pane (#3285).
  * The wheel's last screen, the caret's place and the wrap width are read off it.
  */
class PaneSizeFollowsLayoutSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]

  private val windowSize = ViewportSize(120, 40)
  private val panel      = SurfaceId("outline")
  private val code       = Vector.tabulate(98)(line => s"val value$line = compute($line)").mkString("\n")

  private val inProseColumn =
    AppConfig.default.withSurfaceConfig(AppConfig.default.surfaceConfig.copy(wrapColumn = WrapColumn.Cells(60)))

  final private class Editor(config: AppConfig = AppConfig.default):

    private val stateManager = (for
      manager <- acquire(
        StateManager(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("pane-size")),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      _        <- manager.updateState(state => state.copy(persisted = state.persisted.copy(config = config)))
      bufferId <- manager.createBuffer(code, None)
      _ <- manager.updateState(state =>
        state.copy(persisted =
          state.persisted.copy(buffers =
            state.persisted.buffers.updatedWith(bufferId)(
              _.map(buffer => buffer.copy(document = buffer.document.copy(language = Some(LanguageId.Scala))))
            )
          )
        )
      )
      state <- manager.getCurrentState
      _     <- manager.setBufferForPane(state.persisted.layout.editorPanes.keys.head, bufferId)
      _     <- manager.applyEvent(ResizeEvent(windowSize))
    yield manager).unsafeRunSync()

    def state: AppState                                = stateManager.getCurrentState.unsafeRunSync()
    def send(events: Event*): Unit                     = events.foreach(stateManager.applyEvent(_).unsafeRunSync())
    def update(transition: AppState => AppState): Unit = stateManager.updateState(transition).unsafeRunSync()

    def dockPanel(position: PanelPosition, size: Int): Unit =
      update(dock(_, panel, PanelContent.Outline(Nil), position, size))

    def shown: Buffer = state.activeBuffer.getOrElse(fail("no buffer is shown"))

    /** The rows and columns each shown buffer records. */
    def recorded: Map[BufferId, (Int, Int)] = sizes(state)

    /** The rows and columns the layout gives each now. */
    def laidOut: Map[BufferId, (Int, Int)] = sizes(LayoutEngine.syncViewportDimensions(state, windowSize))

    private def sizes(of: AppState): Map[BufferId, (Int, Int)] =
      of.persisted.layout.editorPanes.values
        .flatMap(_.bufferId)
        .flatMap(of.persisted.buffers.get)
        .map(buffer => buffer.id -> (buffer.viewport.visibleLines, buffer.viewport.visibleColumns))
        .toMap

  private def changing(editor: Editor)(change: Editor => Unit): Unit =
    val before = editor.recorded
    change(editor)
    withClue("the change left the pane as it was: ")(editor.laidOut should not be before)
    editor.recorded shouldBe editor.laidOut

  for position <- PanelPosition.values do
    s"A pane beside a panel docked at the ${position.toString.toLowerCase}" should "record the size it is left, and the one it gets back" in {
      val editor = Editor()
      changing(editor)(_.dockPanel(position, 12))
      changing(editor)(
        _.update(state =>
          val layout = state.persisted.layout
          state.copy(persisted =
            state.persisted.copy(layout =
              layout.copy(workspaceTree =
                layout.workspaceTree.map(tree => tree.resizeSurface(panel, 0.45).getOrElse(tree))
              )
            )
          )
        )
      )
      changing(editor)(
        _.update(state =>
          val layout = state.persisted.layout
          state.copy(
            persisted = state.persisted
              .copy(layout = layout.copy(workspaceTree = layout.workspaceTree.flatMap(_.removeSurface(panel)))),
            runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == panel))
          )
        )
      )
    }

  "A pane whose docked panel is expanded" should "record the size it has once it is restored" in {
    val editor = Editor()
    editor.dockPanel(PanelPosition.Bottom, 12)
    changing(editor)(_.update(expand(_, panel)))
    changing(editor)(
      _.update(state =>
        state.copy(persisted =
          state.persisted.copy(layout = state.persisted.layout.copy(maximizedWorkspaceNodeId = None))
        )
      )
    )
  }

  for (split, name) <- List(SplitPaneHorizontal -> "side by side", SplitPaneVertical -> "one above the other") do
    s"Panes split $name" should "record their share, and the whole when one closes" in {
      val editor = Editor()
      changing(editor)(_.send(split))
      changing(editor)(_.send(ClosePane))
    }

  "A pane" should "record its size for a document that has just been opened in it" in
    changing(Editor())(_.send(NewTab))

  it should "record the room the tab strip gives back with one document left, and takes for a second" in {
    val editor = Editor(AppConfig.default.withTabStrip(TabStripMode.Auto))
    editor.state.showsTabStrip shouldBe true
    val beside = editor.recorded.values.toList
    val only   = editor.shown.id
    editor.update(state =>
      state.copy(persisted =
        state.persisted.copy(
          buffers = state.persisted.buffers.filter((id, _) => id == only),
          bufferOrder = state.persisted.bufferOrder.filter(_ == only)
        )
      )
    )
    editor.state.showsTabStrip shouldBe false
    // The strip's own row and the gap below it, and the margin a window keeps only round docked chrome (#3343).
    editor.recorded.values.toList shouldBe beside.map((rows, columns) => (rows + 4, columns + 2))
    editor.recorded shouldBe editor.laidOut
    editor.send(NewTab)
    editor.recorded.values.toList shouldBe beside
    editor.recorded shouldBe editor.laidOut
  }

  it should "record the prose column its document takes on becoming prose" in
    changing(Editor(inProseColumn))(
      _.update(state =>
        state.copy(persisted =
          state.persisted.copy(buffers =
            state.persisted.buffers.map((id, buffer) =>
              id -> buffer.copy(document = buffer.document.copy(language = Some(LanguageId.Markdown)))
            )
          )
        )
      )
    )

  it should "record the row a title bar the window draws itself takes" in
    changing(Editor())(_.send(TitleBarDrawnInApp))

  it should "record the column a longer line number takes" in {
    val editor = Editor(AppConfig.default.withLineNumbers(true))
    editor.send(MoveToEndOfFile)
    changing(editor)(_.send(InsertChar('\n'), InsertChar('\n')))
  }

  "A commit that changes no pane's size" should "not lay the window out again" in {
    val before = Editor().state
    val popup = UiSurface(
      SurfaceId("popup"),
      SurfaceContent.QuickInfo("a popup"),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    val refocused = before.copy(
      persisted = before.persisted.copy(focus = Focus.Surface(popup.id)),
      runtime = before.runtime.copy(uiSurfaces = before.runtime.uiSurfaces :+ popup)
    )
    val computed = refocused.runtime.chromeLayouts.computationCount

    (PaneSizeSettled.settled(before, refocused, TestMeasure.wrapCache()) eq refocused) shouldBe true
    refocused.runtime.chromeLayouts.computationCount shouldBe computed
  }

  "A caret on the last line" should "stay in the pane when a panel is docked under it" in {
    val editor = Editor()
    editor.send(MoveToEndOfFile)
    editor.dockPanel(PanelPosition.Bottom, 14)
    val viewport = editor.shown.viewport
    editor.shown.editing.cursorPositions
      .map(_.line)
      .max should be < viewport.topLine + editor.laidOut(editor.shown.id)._1
  }

  "The wheel" should "stop with the last line in a pane a panel has shortened" in {
    val editor = Editor()
    editor.dockPanel(PanelPosition.Bottom, 14)
    editor.send(ScrollDown(1000))
    editor.shown.viewport.topLine shouldBe 98 - editor.laidOut(editor.shown.id)._1
  }
