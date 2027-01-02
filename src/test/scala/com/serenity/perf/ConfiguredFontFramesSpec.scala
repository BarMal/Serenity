package com.serenity.perf

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import com.serenity.{ChromeOn, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame drawn in the configured fonts puts a caret-anchored surface where layout put it against the text: its pixels
  * never fall on the anchor's line. A screenshot drawn in other fonts than layout measured with can show the surface
  * over the line it hangs below.
  */
class ConfiguredFontFramesSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)
  private val anchor   = CursorPosition(30, 10)

  private def prose(withSurface: Boolean): AppState =
    val buffer = Buffer
      .fromString(bufferId, List.fill(40)("A line of prose that a writer might type.").mkString("\n"))
      .copy(editing = EditingState(List(anchor)))
    val initial = AppState.initial(ChromeOn.config)
    val surfaces =
      if withSurface then
        List(
          UiSurface(
            SurfaceId("find"),
            SurfaceContent.ModalWorkflow(Modal.Find(TextField.of("prose"), Vector.empty, 0)),
            SurfacePresentation.Floating(Some(anchor), SurfacePlacement.BelowCursor)
          )
        )
      else Nil
    initial.copy(
      persisted = initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = initial.runtime.copy(anchorWraps = TestMeasure.anchorWraps(), uiSurfaces = surfaces)
    )

  /** The anchor line's text box, top and bottom in device pixels. */
  private def anchorLine(state: AppState): (Int, Int) =
    val fonts  = state.persisted.config.editorConfig.fontConfig
    val window = ConfiguredFontFrames.viewportFor(state)
    val content = LayoutEngine
      .laidOutPanes(state, LayoutEngine.calculateLayoutWithUI(state, window))
      .layouts
      .get(paneId)
      .map(_.contentRect)
      .getOrElse(fail("no pane"))
    val text = PaneTextLayout.build(
      state,
      state.persisted.buffers(bufferId),
      content,
      FontLoader.previewSpecForRole(fonts, TypographyRole.Code),
      FontLoader.previewSpecForRole(fonts, TypographyRole.Prose),
      None,
      state.runtime.anchorWraps.lines
    )
    val rows  = TextRowMetrics.forSnapshot(content, text.gridMetrics, text.snapshot, text.snapshot.usesMeasuredLayout)
    val row   = text.snapshot.navigationGeometry.visualRowIndexFor(anchor).getOrElse(fail("anchor not laid out"))
    val scale = LaptopFrameBenchmarks.DeviceScale
    (
      math.floor(rows.lineTopPx(row) * scale).toInt,
      math.ceil((rows.lineTopPx(row) + rows.rowHeightPx(row)) * scale).toInt
    )

  "A frame in the configured fonts" should "leave the anchor's line untouched by the surface hung below it" in {
    val caches = TestMeasure.renderCaches()
    val without = ConfiguredFontFrames.render(
      prose(withSurface = false),
      caches,
      LaptopFrameBenchmarks.frameImage(),
      cursorVisible = false
    )
    val withPanel = ConfiguredFontFrames.render(
      prose(withSurface = true),
      TestMeasure.renderCaches(),
      LaptopFrameBenchmarks.frameImage(),
      cursorVisible = false
    )
    val (top, bottom) = anchorLine(prose(withSurface = true))

    val changed = for
      y <- top until bottom
      x <- 0 until without.widthPx
      if without.rgbAt(x, y) != withPanel.rgbAt(x, y)
    yield (x, y)

    withClue(s"anchor line at device rows $top-$bottom: ")(changed.headOption shouldBe None)
  }
