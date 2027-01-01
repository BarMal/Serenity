package com.serenity.state.manager

import com.serenity.TestWorkspaceTrees
import com.serenity.config.{AppConfig, InterfaceDensity}
import com.serenity.keystroke.events.MouseClick
import com.serenity.state.models.*
import com.serenity.state.reducers.{ModalStateReducer, PeekStateReducer}
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.accessibility.AccessibilitySnapshot
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.{OverlayViewModel, TextOverlayRenderer}
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A dialog's rows are as tall as a menu's: what the interface density makes a row of the interface font, in whole
  * pixels, in a frame as tall as they are. A terminal's rows are cells, as ever.
  */
class DialogRowHeightSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val fonts = AppConfig.conventional.editorConfig.fontConfig
    .copy(fontSize = 14f, uiFontSize = 14f, uiFontFamily = BundledFontSpecs.interSubset(14f).family)
  private val metrics  = TestMeasure.cellMetrics(FontLoader.previewCodeSpec(fonts))
  private val viewport = ViewportSize(90, 50)

  private val heights =
    List(InterfaceDensity.Compact -> 17, InterfaceDensity.Comfortable -> 23, InterfaceDensity.Spacious -> 29)

  private val confirm = Modal.Confirm(ConfirmPrompt.startedInSafeMode(2))

  private val dialogs: List[(String, Modal)] = List(
    "Find"     -> Modal.Find(TextField.of("text"), Vector(FindResult(1, 0), FindResult(2, 0)), 0),
    "Replace"  -> Modal.ReplaceWorkflow(ReplaceWorkflowState("text", "word")),
    "A prompt" -> Modal.TextPrompt(TextPrompt.gotoLine("12")),
    "The file dialog" -> Modal.FileWorkflow(
      FileWorkflowState(FileWorkflowMode.Open, "n", "/home/", suggestions = List(FileWorkflowSuggestion("notes", true)))
    ),
    "A confirmation" -> confirm
  )

  private def editing(density: InterfaceDensity): AppState =
    val buffer = Buffer.fromString(BufferId(1), "text\n" * 60)
    val start  = AppState.initial(AppConfig.conventional.withFontConfig(fonts).withInterfaceDensity(density))
    start.copy(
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

  private def showing(modal: Modal, density: InterfaceDensity): AppState =
    ModalStateReducer.show(modal, editing(density)).state

  private def idOf(state: AppState): SurfaceId =
    state.topModal.map(_.id).orElse(state.runtime.uiSurfaces.lastOption.map(_.id)).getOrElse(fail("nothing is open"))

  private def frameOf(state: AppState): LayoutRect =
    UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(idOf(state)))
      .getOrElse(fail("it is not laid out"))
      .frameRect

  private def planOf(modal: Modal, state: AppState): ResolvedSurfaceComposition =
    ModalSurfaceComposition.forState(modal, frameOf(state), state).getOrElse(fail("no plan"))

  private def px(rows: Double): Int = math.round(rows * metrics.lineHeight).toInt

  for
    (density, rowPx) <- heights
    (name, modal)    <- dialogs
  do
    s"$name at $density density" should s"have rows $rowPx px tall in a frame that holds them and no more" in {
      val state  = showing(modal, density)
      val cells  = frameOf(state)
      val plan   = planOf(modal, state)
      val frame  = plan.frame.getOrElse(fail("it is framed by whole cells"))
      val bottom = plan.paintBoxes.map(_.rect.bottom).max

      // A message that wraps is 17 px a line at every density, half of what each line gives up above it and half below.
      val continued = plan.paintBoxes.filter(_.continuesLine)
      val (wrapped, rows) = plan.paintBoxes.partition(box =>
        box.continuesLine || continued.exists(next => (next.rect.y - box.rect.bottom).abs < 0.001)
      )
      def savedAbove(box: SurfacePaintBox) = continued.count(_.rect.y < box.rect.y) * (rowPx - 17)

      wrapped.map(box => px(box.rect.height)).filter(_ != 17) shouldBe empty
      rows.map(box => px(box.rect.height)).distinct shouldBe List(rowPx)
      rows.map(box => px(box.rect.y - frame.y) - metrics.charWidth + savedAbove(box)).filter(_ % rowPx != 0) shouldBe
        empty
      px(frame.bottom - bottom) shouldBe metrics.charWidth
      (frame.y, frame.width) shouldBe ((cells.y.toDouble, cells.width.toDouble))
      px(frame.height) should be <= cells.height * metrics.lineHeight
      px(frame.height) should be > (cells.height - 1) * metrics.lineHeight
    }

  "A confirmation" should "give the click to the answer drawn under the pointer" in
    heights.foreach { (density, _) =>
      val state = showing(confirm, density)
      planOf(confirm, state).hitRegions.foreach { answer =>
        List(0.5, answer.rect.height * metrics.lineHeight - 1.5).foreach { down =>
          val xPx = math.round((answer.rect.x + 1) * metrics.charWidth).toInt
          val yPx = math.floor(answer.rect.y * metrics.lineHeight + down).toInt
          val click =
            MouseClick(xPx / metrics.charWidth, yPx / metrics.lineHeight, pixelX = Some(xPx), pixelY = Some(yPx))

          withClue(s"$density, $down px down ${answer.semanticLabel}: ") {
            ModalMouseHitTesting.modalHitAt(click, state).map(_._2.focusId) shouldBe Some(answer.focusId)
          }
        }
      }
    }

  "A field's caret" should "be in the middle of its row, as its text is" in {
    val find  = Modal.Find(TextField.of("text"), Vector.empty, 0)
    val state = showing(find, InterfaceDensity.Spacious)
    val view = OverlayViewModel
      .fromState(state, LayoutEngine.calculateLayoutWithUI(state, viewport))
      .all
      .find(_.surfaceId.contains(idOf(state)))
      .getOrElse(fail("no view"))
    val caches = TestMeasure.renderCaches()
    val caret = TextOverlayRenderer
      .caretOf(view, state.persisted.config, FontLoader.previewUiSpec(fonts), metrics, caches.measuredAdvances, true)
      .getOrElse(fail("no caret"))
    val field = planOf(find, state).paintBoxes.find(_.cursorOffset.isDefined).getOrElse(fail("no field")).rect

    caret.heightPx shouldBe metrics.lineHeight
    (caret.yPx - px(field.y)) shouldBe (29 - metrics.lineHeight) / 2
  }

  "What a hover says" should "be in rows of the same height" in
    heights.foreach { (density, rowPx) =>
      val state = PeekStateReducer
        .show(PeekContent.QuickInfo("one\ntwo\nthree"), CursorPosition(8, 0), editing(density))
        .state
      val view = OverlayViewModel
        .fromState(state, LayoutEngine.calculateLayoutWithUI(state, viewport))
        .all
        .find(_.surfaceId.contains(idOf(state)))
        .getOrElse(fail("no view"))
      val plan = view.composition.getOrElse(fail("no plan"))

      plan.paintBoxes.map(box => px(box.rect.height)) shouldBe List(rowPx, rowPx, rowPx)
      plan.frame.map(frame => px(frame.height)) shouldBe Some(3 * rowPx + 2 * metrics.charWidth)
    }

  "Assistive technology" should "be told of each answer in the cells it is drawn in" in {
    val state   = showing(confirm, InterfaceDensity.Comfortable)
    val answers = planOf(confirm, state).hitRegions
    val told    = AccessibilitySnapshot.from(state, viewport).nodes.filter(_.id.contains("/control:"))

    told.map(_.name) shouldBe answers.map(_.semanticLabel)
    told.map(_.bounds).zip(answers).foreach { (bounds, answer) =>
      bounds.y.toDouble should be <= answer.rect.y
      bounds.bottom.toDouble should be >= answer.rect.bottom
    }
  }
