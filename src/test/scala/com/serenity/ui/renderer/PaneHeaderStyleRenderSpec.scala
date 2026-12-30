package com.serenity.ui.renderer

import java.nio.file.{Files, Paths}

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ConfigManagerTestSupport, PaneHeaderStyle}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{CompositionPreview, CompositionRevisions}
import com.serenity.testkit.{BundledFontSpecs, TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{FramePixels, MockRenderSurface, SkiaFrames, TestTemp, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The two looks of an editor pane's header, as pixels: `quiet` lies on the page and marks the active pane with a line,
  * `filled` colours the whole strip.
  */
class PaneHeaderStyleRenderSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(100, 16)
  private val active   = PaneId(0)
  private val other    = PaneId(1)
  private val codeFont = BundledFontSpecs.monaspaceNeon(14.0f)
  private val metrics  = TestMeasure.cellMetrics(codeFont)
  private val line     = RenderColor.fromArgb(0xffcc5522)
  private val theme    = Theme.dark.copy(ownActivePane = Some(line))

  private def bufferNamed(id: Int, name: String): Buffer =
    val buffer = Buffer.fromString(BufferId(id), "text")
    buffer.copy(document = buffer.document.copy(filePath = Some(Paths.get(name))))

  private def stateWith(style: PaneHeaderStyle): AppState =
    val base    = AppState.initial(AppConfig.default.withPaneHeaders(true).withPaneHeaderStyle(style))
    val buffers = List(bufferNamed(1, "one.md"), bufferNamed(2, "two.md"))
    base.copy(
      persisted = base.persisted.copy(
        buffers = buffers.map(buffer => buffer.id -> buffer).toMap,
        bufferOrder = buffers.map(_.id),
        layout = Layout(
          editorPanes = Map(
            active -> EditorPane.withBuffer(active, BufferId(1)),
            other  -> EditorPane.withBuffer(other, BufferId(2))
          ),
          activeEditorPaneId = Some(active),
          workspaceTree = Some(TestWorkspaceTrees.linear(active, other))
        ),
        theme = theme,
        focus = Focus.EditorPane(active)
      ),
      runtime = base.runtime.copy(viewportSize = Some(viewport))
    )

  /** How often each colour is found in the header of `pane`. */
  private def headerColours(style: PaneHeaderStyle, pane: PaneId): Map[Int, Int] =
    val state    = stateWith(style)
    val widthPx  = viewport.width * metrics.charWidth
    val heightPx = viewport.height * metrics.lineHeight
    val frame    = SkiaFrames.newFrame(widthPx, heightPx)
    val caches   = TestMeasure.renderCaches()
    val surface  = SkiaFrames.surfaceOver(frame, metrics, codeFont, widthPx, heightPx, 1.0, persists = false, caches)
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
    colours(frame, headerRect(state, pane))

  private def headerRect(state: AppState, pane: PaneId): LayoutRect =
    val layout = LayoutEngine.calculateLayout(state, viewport)
    LayoutEngine.calculateEditorWorkspaceLayout(state, layout).paneLayouts(pane).headerRect

  private def colours(frame: FramePixels, rect: LayoutRect): Map[Int, Int] =
    val points = for
      y <- rect.y * metrics.lineHeight until rect.bottom * metrics.lineHeight
      x <- rect.x * metrics.charWidth until rect.right * metrics.charWidth
    yield frame.rgbAt(x, y) & 0xffffff
    points.groupMapReduce(identity)(_ => 1)(_ + _)

  private def count(found: Map[Int, Int], colour: RenderColor): Int = found.getOrElse(colour.argb & 0xffffff, 0)

  "A quiet header" should "lie on the page, with a line in the active-pane colour under the active one only" in {
    val (current, idle) = (headerColours(PaneHeaderStyle.Quiet, active), headerColours(PaneHeaderStyle.Quiet, other))

    List(current, idle).foreach { found =>
      count(found, theme.background) should be > found.values.sum / 2
      count(found, theme.selection.background) shouldBe 0
      count(found, theme.panel.background) shouldBe 0
    }
    count(current, line) should be > 0
    count(idle, line) shouldBe 0
  }

  it should "centre the active pane's title at its bold width" in {
    val state    = stateWith(PaneHeaderStyle.Quiet)
    val surface  = new MockRenderSurface(viewport.width, viewport.height)
    val bodyFont = TestFontSpecs.logical("SansSerif", 14.0f)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      viewport,
      codeFont,
      bodyFont,
      metrics,
      None,
      TestMeasure.renderCaches()
    )

    val title = surface.drawRunPxCalls.find(_.s == "one.md").getOrElse(fail("expected the title to be drawn"))
    val header = EditorLayoutContract
      .from(state, viewport, LayoutEngine.calculateLayoutWithUI(state, viewport))
      .paneTitleRect(active)
      .getOrElse(fail("expected the active pane to have a title"))
    title.activeStyle.isBold shouldBe true
    title.xPx + title.bgWidthPx / 2 shouldBe (header.x + header.width / 2.0f) * metrics.charWidth +- 0.01f
  }

  "A filled header" should "take the selection colour when active and the panel's when not, with no line" in {
    val (current, idle) = (headerColours(PaneHeaderStyle.Filled, active), headerColours(PaneHeaderStyle.Filled, other))

    count(current, theme.selection.background) should be > current.values.sum / 2
    count(idle, theme.panel.background) should be > idle.values.sum / 2
    count(current, line) shouldBe 0
  }

  "ui.pane_header_style" should "be quiet by default, and read either name" in {
    def styleIn(content: String): PaneHeaderStyle =
      val file = TestTemp.file("serenity-pane-header-style", ".conf")
      Files.writeString(file, content)
      ConfigManagerTestSupport.loadConfigResult(Some(file.toString)).config.interfaceConfig.paneHeaderStyle

    AppConfig.default.interfaceConfig.paneHeaderStyle shouldBe PaneHeaderStyle.Quiet
    styleIn("ui.pane_header_style = filled\n") shouldBe PaneHeaderStyle.Filled
    styleIn("ui.pane_header_style = quiet\n") shouldBe PaneHeaderStyle.Quiet
  }

  "A theme that names no active-pane colour" should "use its panel border" in {
    Theme.dark.activePane shouldBe Theme.dark.panelBorder
  }
