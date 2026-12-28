package com.serenity.ui.renderer

import com.serenity.config.AppConfig
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{CompositionPreview, CompositionRevisions}
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{DockedPanelFixtures, FramePixels, SkiaFrames, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A docked Markdown preview is one sheet in the document's own background: its rows are not boxes on a panel of
  * another colour. Only inline code keeps a panel-coloured ground of its own.
  */
class MarkdownPreviewGroundSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(100, 20)
  private val bufferId = BufferId(1)
  private val paneId   = PaneId(0)
  private val preview  = SurfaceId("preview")
  private val codeFont = BundledFontSpecs.monaspaceNeon(14.0f)
  private val metrics  = TestMeasure.cellMetrics(codeFont)

  private def stateShowing(text: String, theme: Theme): AppState =
    val loaded = Buffer.fromString(bufferId, text)
    val buffer = loaded.copy(
      document = loaded.document.copy(language = Some(LanguageId.Markdown)),
      viewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = viewport.height, visibleColumns = viewport.width)
    )
    val base = AppState.initial(AppConfig.default)
    val state = base.copy(
      persisted = base.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = theme,
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime.copy(viewportSize = Some(viewport))
    )
    DockedPanelFixtures.dock(
      state,
      preview,
      SurfaceContent.MarkdownPreview(bufferId, "notes.md"),
      PanelPosition.Right,
      40
    )

  /** How many pixels inside the preview's frame are exactly `colour`. */
  private def pixelsOf(colour: RenderColor, text: String, theme: Theme): Int =
    val state   = stateShowing(text, theme)
    val widthPx = viewport.width * metrics.charWidth
    val height  = viewport.height * metrics.lineHeight
    val frame   = SkiaFrames.newFrame(widthPx, height)
    val caches  = TestMeasure.renderCaches()
    val surface = SkiaFrames.surfaceOver(frame, metrics, codeFont, widthPx, height, 1.0, persists = false, caches)
    RendererEntryPoints.render(
      CompositionPreview.displayed(state, new CompositionRevisions),
      cursorVisible = false,
      surface,
      viewport,
      codeFont,
      codeFont,
      metrics,
      None,
      caches
    )
    surface.flush()
    val panel = LayoutEngine
      .calculateLayout(state, viewport)
      .pinnedPanelRects
      .getOrElse(PanelPosition.Right, fail("no docked preview"))
    countWithin(frame, panel, colour)

  private def countWithin(frame: FramePixels, rect: LayoutRect, colour: RenderColor): Int =
    val wanted = colour.argb & 0xffffff
    val points = for
      y <- rect.y * metrics.lineHeight until rect.bottom * metrics.lineHeight
      x <- rect.x * metrics.charWidth until rect.right * metrics.charWidth
    yield frame.rgbAt(x, y) & 0xffffff
    points.count(_ == wanted)

  private val prose = "# Heading\n\nA short paragraph of plain prose.\n\n- an item\n- another item\n"

  for (name, theme) <- List("dark" -> Theme.dark, "light" -> Theme.light) do
    s"A docked Markdown preview in the $name theme" should "show no panel colour around or between its rows" in {
      pixelsOf(theme.panel.background, prose, theme) shouldBe 0
      pixelsOf(theme.background, prose, theme) should be > 0
    }

    it should "keep the panel colour behind inline code" in {
      pixelsOf(theme.panel.background, s"${prose}\nSome `code` here.\n", theme) should be > 0
    }
