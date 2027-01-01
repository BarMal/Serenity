package com.serenity.state.manager

import cats.syntax.functor.toFunctorOps
import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, InterfaceDensity}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.keystroke.events.MouseMove
import com.serenity.state.models.*
import com.serenity.state.reducers.Transition
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.{SkiaFrames, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A menu's rows are as tall as the interface density makes a row of the interface font, in whole pixels, and what is
  * highlighted is what the mouse is on. A terminal's rows are cells, as ever.
  */
class MenuRowHeightSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val fonts = AppConfig.conventional.editorConfig.fontConfig
    .copy(fontSize = 14f, uiFontSize = 14f, uiFontFamily = BundledFontSpecs.interSubset(14f).family)
  private val font     = FontLoader.previewCodeSpec(fonts)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val viewport = ViewportSize(90, 50)

  private val heights = List(
    InterfaceDensity.Compact     -> 17,
    InterfaceDensity.Comfortable -> 23,
    InterfaceDensity.Spacious    -> 29
  )

  private val items = List("Undo", "Cut", "Copy", "Paste", "Select All").map { label =>
    val command = Command.typed(label, label, CommandIntent.Edit(EditIntent.Copy), label = label)
    ContextMenuItem.running(command.name, label, command)
  }

  private def opened(density: InterfaceDensity, count: Int = items.size, change: AppConfig => AppConfig = identity) =
    val buffer = Buffer.fromString(BufferId(1), "text\n" * 60)
    val start  = AppState.initial(change(AppConfig.conventional.withFontConfig(fonts).withInterfaceDensity(density)))
    val state = start.copy(
      persisted = start.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = Layout(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(TestWorkspaceTrees.linear(PaneId(0)))
        ),
        focus = Focus.EditorPane(PaneId(0))
      ),
      runtime = start.runtime.copy(viewportSize = Some(viewport), anchorWraps = TestMeasure.anchorWraps())
    )
    val menu = ContextMenu("editor", Focus.EditorPane(PaneId(0)), List.fill(count)(items).flatten.take(count))
    EditorContextMenuHitTesting.withMenu(state, menu, CursorPosition(2, 0))

  private def frameOf(state: AppState): LayoutRect =
    val surface = state.contextMenuSurface.getOrElse(fail("no menu is open"))
    UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(surface.id))
      .getOrElse(fail("the menu is not laid out"))
      .frameRect

  private def planOf(state: AppState): ResolvedSurfaceComposition =
    state.contextMenuSurface.map(_.content) match
      case Some(SurfaceContent.ContextMenu(menu)) =>
        ContextMenuSurfaceComposition.forState(menu, frameOf(state), state)
      case other => fail(s"expected a menu, got $other")

  private def rowsOf(state: AppState): List[LogicalPixelRect] =
    planOf(state).paintBoxes.filter(_.kind == SurfacePaintKind.ActionItem).map(_.rect)

  /** The row chosen once the pointer has moved, from a menu with none chosen. */
  private def chosenAfter(move: MouseMove, state: AppState): Option[Int] =
    val unchosen = ContextMenuChain.updatedLeaf(state)(_.withSelectedIndex(-1))
    val moved    = Transition.run(unchosen)(EditorContextMenuHitTesting.hover(move, unchosen).void).state
    ContextMenuChain.of(moved).lastOption.map(_._2.selectedIndex)

  private def px(rows: Double): Double = rows * metrics.lineHeight

  for (density, height) <- heights do
    s"A menu's rows at $density" should s"be $height pixels tall, one under another on whole pixels" in {
      val rows = rowsOf(opened(density))
      rows should have size items.size
      rows.foreach { row =>
        px(row.height) shouldBe height.toDouble +- 1e-6
        px(row.y) shouldBe math.round(px(row.y)).toDouble +- 1e-6
      }
      rows.zip(rows.drop(1)).foreach((above, below) => below.y shouldBe above.bottom +- 1e-9)
    }

    it should "have the same space round them on every side, and none to spare" in {
      val state = opened(density)
      val plan  = planOf(state)
      val frame = plan.frame.getOrElse(fail("no frame of its own"))
      val rows  = plan.paintBoxes.map(_.rect)
      val side  = (rows.head.x - frame.x) * metrics.charWidth
      side shouldBe metrics.charWidth.toDouble +- 1e-6
      px(rows.head.y - frame.y) shouldBe side +- 1e-6
      px(frame.bottom - rows.last.bottom) shouldBe side +- 1e-6
      val cells = frameOf(state)
      frame.y should be >= cells.y.toDouble
      frame.bottom should be <= cells.bottom + 1e-9
    }

    it should "each be what the mouse is on, over every pixel of it" in {
      val state = opened(density)
      for (row, index) <- rowsOf(state).zipWithIndex; y <- 0 until height do
        val (xPx, yPx) = ((row.x * metrics.charWidth).toInt + 3, math.round(px(row.y)).toInt + y)
        val move       = MouseMove(xPx / metrics.charWidth, yPx / metrics.lineHeight, Some(xPx), Some(yPx))
        withClue(s"row $index, pixel $y: ")(chosenAfter(move, state) shouldBe Some(index))
    }

    it should "show their highlight over exactly that row" in {
      val state   = opened(density)
      val (w, h)  = (viewport.width * metrics.charWidth, viewport.height * metrics.lineHeight)
      val frame   = SkiaFrames.newFrame(w, h)
      val caches  = TestMeasure.renderCaches()
      val surface = SkiaFrames.surfaceOver(frame, metrics, font, w, h, 1.0, persists = false, caches)
      val _ = RendererEntryPoints
        .render(state, true, surface, viewport, font, FontLoader.previewTextSpec(fonts), metrics, None, caches)
      surface.flush()
      val chosen    = rowsOf(state).head
      val highlight = state.persisted.theme.selection.background.argb & 0xffffff
      val column    = math.round(chosen.right * metrics.charWidth).toInt - 2
      val lit       = (0 until h).filter(y => (frame.rgbAt(column, y) & 0xffffff) == highlight)
      lit shouldBe (math.round(px(chosen.y)).toInt until math.round(px(chosen.bottom)).toInt)
    }

  "A menu in the fonts the app starts with" should "have rows of their own height" in {
    val fonts = AppConfig.conventional.editorConfig.fontConfig
    val grid  = TestMeasure.cellMetrics(FontLoader.previewCodeSpec(fonts)).lineHeight
    InterfaceDensity.values.toList.map { density =>
      rowsOf(opened(density, change = _.withFontConfig(fonts))).map(row => math.round(row.height * grid).toInt).distinct
    } shouldBe List(List(16), List(21), List(27))
  }

  "A menu's items" should "be as far apart as the config says, where it says" in {
    for gapRows <- List(0.0, 0.5, 1.0, 2.0) do
      val apart = opened(InterfaceDensity.Comfortable, change = _.withCommandRunnerItemGapRows(Some(gapRows)))
      val rows  = rowsOf(apart)
      val gapPx = math.round(gapRows * metrics.lineHeight).toDouble
      withClue(s"$gapRows rows: ") {
        rows should have size items.size
        rows.foreach(row => px(row.height) shouldBe 23.0 +- 1e-6)
        rows.zip(rows.drop(1)).foreach((above, below) => px(below.y - above.bottom) shouldBe gapPx +- 1e-6)
      }
  }

  "A menu taller than the window" should "keep whole rows, the chosen one among them" in {
    val rows = rowsOf(opened(InterfaceDensity.Spacious, count = 60))
    rows.size should (be > 5 and be < 60)
    rows.foreach(row => px(row.height) shouldBe 29.0 +- 1e-6)
  }

  "A submenu" should "have its first row level with the row that opened it, however deep" in {
    val inner   = items.take(3)
    val middle  = items.take(2) :+ ContextMenuItem("deeper", "Deeper", ContextMenuAction.Open(inner))
    val submenu = ContextMenuItem("more", "More", ContextMenuAction.Open(middle))
    for density <- InterfaceDensity.values; row <- 0 to 4 do
      val state  = opened(density, change = identity)
      val parent = ContextMenuChain.updatedLeaf(state)(menu => menu.copy(items = items.patch(row, List(submenu), 0)))
      val second = ContextMenuChain.pointedAt(parent, 0, row)
      val third  = ContextMenuChain.pointedAt(second, 1, 2)
      withClue(s"$density, row $row: ") {
        ContextMenuChain.of(third) should have size 3
        rowsOf(second).head.y shouldBe rowsOf(parent)(row).y +- 1e-9
        rowsOf(third).head.y shouldBe rowsOf(second)(2).y +- 1e-9
      }
  }

  "A terminal's menu" should "keep its rows of whole cells" in {
    val state = opened(InterfaceDensity.Comfortable)
    val tui   = state.copy(runtime = state.runtime.copy(capabilities = FrontendCapabilities.tui()))
    val rows  = rowsOf(tui)
    planOf(tui).frame shouldBe None
    rows.foreach(row => row.height shouldBe 1.0)
    rows.zip(rows.drop(1)).foreach((above, below) => below.y shouldBe above.y + 1.0)
  }
