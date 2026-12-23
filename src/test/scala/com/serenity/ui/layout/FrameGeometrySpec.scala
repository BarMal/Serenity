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
