package com.serenity

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A surface hung off a place in prose clears that place's whole text line, however tall the line is: a row of large
  * prose is several screen cells tall, and a surface placed one cell under the row's top would cover the rest of it.
  */
class ProseAnchoredSurfaceSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)
  private val window   = ViewportSize(100, 40)
  private val surface  = SurfaceId("find")

  /** Prose at a size whose rows are taller than two screen cells. */
  private def stateWith(anchor: CursorPosition, placement: SurfacePlacement): AppState =
    val buffer = Buffer
      .fromString(bufferId, List.fill(60)("words of prose that wrap").mkString("\n"))
      .copy(editing = EditingState(List(anchor)))
    val initial = AppState.initial(ChromeOn.config)
    val large = initial.persisted.config.withFontConfig(
      initial.persisted.config.editorConfig.fontConfig.copy(textFontSize = 40f)
    )
    initial.copy(
      persisted = initial.persisted.copy(
        config = large,
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(surface)
      ),
      runtime = initial.runtime.copy(
        anchorWraps = TestMeasure.anchorWraps(),
        uiSurfaces = List(
          UiSurface(
            surface,
            SurfaceContent.ModalWorkflow(Modal.Find(TextField.of("prose"), Vector.empty, 0)),
            SurfacePresentation.Floating(Some(anchor), placement)
          )
        )
      )
    )

  /** The anchor line's text box, in pixels, and the surface's top and bottom, in pixels, as the scene lays them out. */
  private def placed(state: AppState, anchor: CursorPosition): (Int, Int, Int, Int) =
    val fonts = state.persisted.config.editorConfig.fontConfig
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
    val rows = TextRowMetrics.forSnapshot(content, text.gridMetrics, text.snapshot, text.snapshot.usesMeasuredLayout)
    val row  = text.snapshot.navigationGeometry.visualRowIndexFor(anchor).getOrElse(fail("anchor not laid out"))
    val rect = UiSceneSnapshot.from(state, window).floatingRect(surface).getOrElse(fail("surface not laid out"))
    val cell = text.gridMetrics.lineHeight
    (rows.lineTopPx(row), rows.lineTopPx(row) + rows.rowHeightPx(row), rect.y * cell, rect.bottom * cell)

  "A surface below its anchor in large prose" should "start below the anchor line's last pixel" in {
    val anchor                             = CursorPosition(3, 4)
    val (lineTop, lineBottom, top, bottom) = placed(stateWith(anchor, SurfacePlacement.BelowCursor), anchor)

    withClue(s"line $lineTop-$lineBottom px, surface $top-$bottom px: ")(top should be >= lineBottom)
  }

  "A surface above its anchor in large prose" should "end above the anchor line's first pixel" in {
    val anchor                             = CursorPosition(8, 4)
    val (lineTop, lineBottom, top, bottom) = placed(stateWith(anchor, SurfacePlacement.AboveCursor), anchor)

    withClue(s"line $lineTop-$lineBottom px, surface $top-$bottom px: ")(bottom should be <= lineTop)
  }
