package com.serenity.ui.layout

import java.awt.Font

import com.serenity.TestWorkspaceTrees
import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{AwtFonts, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FrameGeometrySpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val monoFont    = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val cellMetrics = TestMeasure.cellMetrics(monoFont)
  private val paneId      = PaneId(0)
  private val bufferId    = BufferId(1)

  private def stateWith(cursor: CursorPosition, focus: Focus): AppState =
    val buffer =
      Buffer.fromString(bufferId, "alpha\nbeta gamma").copy(editing = EditingState(List(cursor)))
    val base = AppState.initial
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = focus,
        config = AppConfig.default.withoutStatusLine.withLineNumbers(false)
      )
    )

  private def geometryOf(state: AppState): FrameGeometry =
    val scene = TestMeasure
      .renderCaches()
      .authoritativeScene
      .forState(state, ViewportSize(60, 12), AwtFonts.spec(monoFont), AwtFonts.spec(monoFont))
    FrameGeometry.of(state, scene, cellMetrics, measuresText = false)

  "FrameGeometry.caret" should "be the focused pane's primary caret, where it is painted" in {
    val state    = stateWith(CursorPosition(1, 3), Focus.EditorPane(paneId))
    val geometry = geometryOf(state)

    geometry.caret shouldBe TextGeometry.caretRect(geometry.scene, paneId, CursorPosition(1, 3), cellMetrics, false)
    geometry.caret should not be empty
  }

  it should "be nothing while the keyboard is outside the document" in {
    geometryOf(stateWith(CursorPosition(1, 3), Focus.Modal)).caret shouldBe None
  }

  "FrameGeometry's text queries" should "answer from the frame's painted layout, for any pane in it" in {
    val geometry = geometryOf(stateWith(CursorPosition(0, 0), Focus.Modal))
    val from     = CursorPosition(1, 2)
    val to       = CursorPosition(1, 3)

    geometry.textRects(paneId, from, to) shouldBe
      TextGeometry.rangeRects(geometry.scene, paneId, from, to, cellMetrics, false)
    geometry.caretAt(paneId, from) shouldBe TextGeometry.caretRect(geometry.scene, paneId, from, cellMetrics, false)
    geometry
      .positionAt(paneId, 40, 20) shouldBe TextGeometry.positionAt(geometry.scene, paneId, 40, 20, cellMetrics, false)
    geometry.textRects(paneId, from, to) should not be empty
  }

  "FrameGeometry.focusedCaret" should "be the focused pane and its primary caret, read from the state alone (#3044)" in {
    FrameGeometry.focusedCaret(stateWith(CursorPosition(1, 3), Focus.EditorPane(paneId))) shouldBe
      Some(paneId -> CursorPosition(1, 3))
  }

  it should "be what the frame's geometry holds" in {
    val state = stateWith(CursorPosition(1, 3), Focus.EditorPane(paneId))
    geometryOf(state).focusedCaret shouldBe FrameGeometry.focusedCaret(state)
  }

  it should "be nothing while the keyboard is outside the document" in {
    FrameGeometry.focusedCaret(stateWith(CursorPosition(1, 3), Focus.Modal)) shouldBe None
  }
