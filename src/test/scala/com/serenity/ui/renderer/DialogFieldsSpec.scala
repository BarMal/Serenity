package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a dialog's fields show of what is typed in them: the caret after it, its place beside its label whichever field
  * is in use, a path as it is written, and text that fills the dialog's width before it wraps.
  */
class DialogFieldsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val fonts   = AppConfig.default.editorConfig.fontConfig
  private val code    = FontLoader.previewCodeSpec(fonts)
  private val ui      = FontLoader.previewUiSpec(fonts)
  private val caches  = TestMeasure.renderCaches()
  private val metrics = TestMeasure.cellMetrics(code)
  private val frame   = LayoutRect(0, 0, 72, 12)

  private def stateIn(cellGrid: Boolean): AppState =
    val initial = AppState.initial(AppConfig.default)
    if cellGrid then initial
    else initial.copy(runtime = initial.runtime.copy(anchorWraps = TestMeasure.anchorWraps()))

  private def planned(modal: Modal, cellGrid: Boolean): ResolvedSurfaceComposition =
    ModalSurfaceComposition.forState(modal, frame, stateIn(cellGrid)).getOrElse(fail("no plan"))

  private def caretXPx(modal: Modal): Int =
    val plan = planned(modal, cellGrid = false)
    TextOverlayRenderer
      .caretOf(view(plan), AppConfig.default, ui, metrics, caches.measuredAdvances, measuresText = true)
      .getOrElse(fail("no caret"))
      .xPx

  private def view(plan: ResolvedSurfaceComposition): TextOverlayView =
    TextOverlayView(frame, composition = Some(plan))

  private def painted(modal: Modal, measures: Boolean): MockRenderSurface =
    val surface = new MockRenderSurface(frame.width, frame.height, measuresText = measures)
    TextOverlayRenderer.render(
      surface,
      view(planned(modal, cellGrid = !measures)),
      Theme.dark,
      AppConfig.default,
      cursorVisible = false,
      ui,
      metrics,
      caches.measuredAdvances
    )
    surface

  private def saving(field: FileWorkflowField, missing: List[String] = Nil): Modal =
    Modal.FileWorkflow(
      FileWorkflowState(
        FileWorkflowMode.SaveAs,
        "draft.md",
        "/home/writer/part two/",
        activeField = field,
        missingPathSegments = missing
      )
    )

  private def rowsOf(surface: MockRenderSurface): List[String] =
    (0 until frame.height).toList.map(y => (0 until frame.width).map(surface.getChar(_, y)).mkString)

  "A file dialog's name" should "have the caret after it while it is the field in use" in {
    val box = planned(saving(FileWorkflowField.Filename), cellGrid = true).paintBoxes
      .find(_.focusId.contains(SurfaceFocusId("filename")))
      .getOrElse(fail("no name"))

    box.cursorOffset shouldBe Some("Filename draft.md".length)
  }

  "A file dialog's path" should "have the caret at its end while it is the field in use, its head elided or not" in {
    val shortPath = caretXPx(saving(FileWorkflowField.Path))
    val long = Modal.FileWorkflow(
      FileWorkflowState(FileWorkflowMode.SaveAs, "draft.md", "/folder" * 40, activeField = FileWorkflowField.Path)
    )

    shortPath should be > metrics.toPixelX("Path /home".length)
    caretXPx(long) should be <= metrics.toPixelX(frame.width - 1)
    caretXPx(long) should be > metrics.toPixelX(frame.width - 1 - "/folder".length * 2)
  }

  it should "be written without gaps, a missing folder included" in {
    val rows = rowsOf(painted(saving(FileWorkflowField.Filename, missing = List("part two")), measures = false))

    rows.exists(_.matches(".*Path +/home/writer/part two/.*")) shouldBe true
  }

  it should "have no more than its letters between its folders where text is measured" in {
    val surface = painted(saving(FileWorkflowField.Filename), measures = true)
    val folders = surface.styledPutStringCalls.filter(call => call.s.endsWith("/"))
    val starts  = folders.map(call => call.x * metrics.charWidth + call.translationXPx)

    folders.map(_.s) shouldBe List("/", "home/", "writer/", "part two/")
    starts.zip(folders).sliding(2).foreach {
      case List((start, folder), (next, _)) =>
        next shouldBe (start + caches.measuredAdvances.advanceOf(folder.s, ui)) +- 0.01
      case _ => fail("one folder")
    }
  }

  "A field's value" should "stand in one column beside its label whether or not it is the field in use" in {
    def columnOf(rows: List[String], label: String, value: String) =
      rows.find(row => row.contains(label) && row.contains(value)).map(_.indexOf(value))
    def replacing(field: ReplaceWorkflowField) =
      rowsOf(
        painted(Modal.ReplaceWorkflow(ReplaceWorkflowState("kept", "left", activeField = field)), measures = false)
      )

    List(ReplaceWorkflowField.Find, ReplaceWorkflowField.ReplaceWith).foreach { field =>
      columnOf(replacing(field), "Find", "kept") shouldBe Some(10)
      columnOf(replacing(field), "Replace", "left") shouldBe Some(10)
    }
    val saved = rowsOf(painted(saving(FileWorkflowField.Path), measures = false))
    columnOf(saved, "Filename", "draft.md") shouldBe Some(11)
    columnOf(saved, "Format", "Markdown") shouldBe Some(11)
  }

  "A field with more in it than fits" should "show what is before the caret, up to the right edge" in {
    val typed = "the quick brown fox jumps over the lazy dog " * 4
    val find  = Modal.Find(com.serenity.ui.widget.TextField.of(typed.trim), Vector.empty, 0)
    val drawn = painted(find, measures = true).drawRunPxCalls
      .find(run => typed.contains(run.s.trim) && run.s.length > 20)
      .getOrElse(fail("the field was not drawn"))
    val count = planned(find, cellGrid = false).paintBoxes
      .find(_.text.contains("No matches"))
      .getOrElse(fail("no count"))
    val right = metrics.toPixelX(count.rect.x.toInt) + math.round(SurfaceTextInset.px(AppConfig.default)).toInt

    drawn.s should endWith("lazy dog")
    caretXPx(find) should be <= right
    caretXPx(find) should be > right - 3 * metrics.charWidth
  }

  it should "show all of it when it fits in pixels, though it has more letters than the row has cells" in {
    val typed = "i" * (frame.width + 10)
    val find  = Modal.Find(com.serenity.ui.widget.TextField.of(typed), Vector.empty, 0)

    painted(find, measures = true).styledPutStringCalls.map(_.s) should contain(typed)
  }

  "A confirmation's answers" should "have the whole height of their rows to be drawn in" in {
    val confirm = Modal.Confirm(ConfirmPrompt.startedInSafeMode(2))
    val answer = planned(confirm, cellGrid = false).paintBoxes
      .find(_.text.contains("Restart normally"))
      .getOrElse(fail("no answer"))
    val rowPx = math.round(answer.rect.height * metrics.lineHeight).toInt
    val topPx = math.round(answer.rect.y * metrics.lineHeight).toInt
    val clips = painted(confirm, measures = true).pixelClipCalls.filter(_.yPx == topPx)

    rowPx should be > metrics.lineHeight
    clips.map(_.heightPx).distinct shouldBe List(rowPx)
  }

  "A dialog's text" should "fill the width it is drawn in before it wraps" in {
    val message =
      "Safe mode uses default settings, without your session, language servers or project tasks, and changes nothing on disk."
    val prompt = ConfirmPrompt.of("Started in Safe Mode", List(message), Nil, blocking = true)
    val lines  = planned(Modal.Confirm(prompt), cellGrid = false).paintBoxes.flatMap(_.text).drop(1)
    val roomPx = (frame.width - 2) * metrics.charWidth - SurfaceTextInset.px(AppConfig.default)
    val next   = lines.lift(1).getOrElse(fail("it did not wrap")).takeWhile(_ != ' ')

    lines.mkString(" ") shouldBe message
    lines.foreach(caches.measuredAdvances.advanceOf(_, ui).toDouble should be <= roomPx)
    caches.measuredAdvances.advanceOf(s"${lines.head} $next", ui).toDouble should be > roomPx
  }

  it should "be drawn whole, however many letters fit its row" in {
    val prompt  = ConfirmPrompt.startedInSafeMode(2)
    val lines   = planned(Modal.Confirm(prompt), cellGrid = false).paintBoxes.filter(!_.selected).flatMap(_.text)
    val surface = painted(Modal.Confirm(prompt), measures = true)
    val drawn   = surface.styledPutStringCalls.map(_.s) ++ surface.drawRunPxCalls.map(_.s)

    lines.map(_.length).max should be > frame.width - 2
    lines.filterNot(drawn.contains) shouldBe empty
  }

  it should "be given the room it is drawn in, and no more" in {
    val prompt = ConfirmPrompt.startedInSafeMode(2)
    val state  = stateIn(cellGrid = false)
    val height = ModalSurfaceComposition.frameHeightFor(Modal.Confirm(prompt), frame.width, state)
    val plan = ModalSurfaceComposition
      .forState(Modal.Confirm(prompt), frame.copy(height = height), state)
      .getOrElse(fail("no plan"))

    val bottom = plan.frame.map(_.bottom).getOrElse(fail("no frame"))

    plan.paintBoxes.map(_.rect.bottom).max should be < bottom
    bottom should (be > (height - 1).toDouble and be <= height.toDouble)
  }
