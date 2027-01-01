package com.serenity.state.manager

import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.config.AppConfig
import com.serenity.state.models.*
import com.serenity.testkit.{ArgbPixels, BundledFontSpecs, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.{SkiaFrames, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a menu's keys and its scroll arrows are drawn, in an interface font whose letters differ in width. */
class MenuKeysAlignedSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val fonts = AppConfig.conventional.editorConfig.fontConfig
    .copy(fontSize = 14f, uiFontSize = 14f, uiFontFamily = BundledFontSpecs.interSubset(14f).family)
  private val font     = FontLoader.previewCodeSpec(fonts)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val viewport = ViewportSize(90, 40)

  private def item(label: String, key: Option[String]): ContextMenuItem =
    val command = Command.typed(label, label, CommandIntent.Edit(EditIntent.Copy), label = label)
    ContextMenuItem.running(label, label, command).copy(accelerator = key)

  private def opened(items: List[ContextMenuItem], selected: Int): AppState =
    val buffer = Buffer.fromString(BufferId(1), "")
    val start  = AppState.initial(AppConfig.conventional.withFontConfig(fonts))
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
    val menu = ContextMenu("Editor", Focus.EditorPane(PaneId(0)), items, selectedIndex = selected)
    EditorContextMenuHitTesting.withMenuAtPointer(state, menu, ScreenPosition(20, 4))

  private def drawn(state: AppState): ArgbPixels =
    val (w, h)  = (viewport.width * metrics.charWidth, viewport.height * metrics.lineHeight)
    val frame   = SkiaFrames.newFrame(w, h)
    val caches  = TestMeasure.renderCaches()
    val surface = SkiaFrames.surfaceOver(frame, metrics, font, w, h, 1.0, persists = false, caches)
    val _ = RendererEntryPoints
      .render(state, true, surface, viewport, font, FontLoader.previewTextSpec(fonts), metrics, None, caches)
    surface.flush()
    frame.pixels

  private def planOf(state: AppState): ResolvedSurfaceComposition =
    val (surface, menu) = ContextMenuChain.of(state).headOption.getOrElse(fail("no menu is open"))
    val frame = UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(surface.id))
      .getOrElse(fail("the menu is not laid out"))
      .frameRect
    ContextMenuSurfaceComposition.forState(menu, frame, state)

  /** The first and last column of `rect`'s row with anything drawn on its background. */
  private def inked(pixels: ArgbPixels, rect: LogicalPixelRect): (Int, Int) =
    val left  = math.round(rect.x * metrics.charWidth).toInt
    val right = math.round(rect.right * metrics.charWidth).toInt
    // Within the row, clear of a divider along its top.
    val rows =
      (math.round(rect.y * metrics.lineHeight).toInt + 3) until math.round(rect.bottom * metrics.lineHeight).toInt - 1
    val background = pixels.rgbAt(right - 1, rows.start) & 0xffffff
    val lit        = (left until right).filter(x => rows.exists(y => (pixels.rgbAt(x, y) & 0xffffff) != background))
    (lit.head, lit.last)

  "A menu's keys" should "all end at the same place, chosen or not, however wide their letters are" in {
    val keys  = List("Ctrl+Shift+S", "Ctrl+I", "Ctrl+/", "Ctrl+M")
    val items = keys.map(key => item("Do it", Some(key)))
    for selected <- List(1, 3) do
      val state  = opened(items, selected)
      val pixels = drawn(state)
      val ends   = planOf(state).paintBoxes.map(box => inked(pixels, box.rect)._2)
      withClue(s"selected $selected, ends $ends: ")(ends.max - ends.min should be <= 2)
  }

  "The rows that say there is more" should "have their arrows in the middle of the menu, to within a letter" in {
    val state  = opened(List.tabulate(60)(index => item(s"Item $index", None)), 30)
    val pixels = drawn(state)
    val plan   = planOf(state)
    val rows   = plan.paintBoxes.filter(_.kind == SurfacePaintKind.Text)
    rows should have size 2
    rows.foreach { row =>
      val (first, last) = inked(pixels, row.rect.copy(x = plan.bounds.x, width = plan.bounds.width))
      val middle        = (plan.bounds.x + plan.bounds.width / 2) * metrics.charWidth
      (first + last + 1) / 2.0 shouldBe middle +- metrics.charWidth.toDouble
    }
  }
