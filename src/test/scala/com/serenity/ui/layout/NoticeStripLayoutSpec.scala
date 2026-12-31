package com.serenity.ui.layout

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{DockedCornerStyle, NoticePlacement, StatusLinePlacement}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Notices lay out as one full-width strip along the top or the bottom edge of the window (#2570 item 9): a question
  * pushes the text and the chrome inward so nothing it refers to is hidden; an info or a warning overlays the text, so
  * the page does not jump. Several notices queue behind the one shown, and a question is always the one shown.
  */
class NoticeStripLayoutSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(100, 30)

  private val saved   = Notice(NoticeLevel.Info, "Saved.")
  private val warning = Notice(NoticeLevel.Warning, "Couldn't back up this session: permission denied.")
  private val failure = Notice(NoticeLevel.Error, "Couldn't save notes.md: the disk is full.")

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New build detected.",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now", "Never")))
  )

  private def base(placement: NoticePlacement, statusLine: Boolean, size: ViewportSize = viewport): AppState =
    val initial = AppState.initial
    val config =
      val placed = initial.persisted.config
        .withDockedCornerStyle(DockedCornerStyle.Flush)
        .withNoticePlacement(placement)
      if statusLine then placed.withStatusLinePlacement(StatusLinePlacement.Pinned) else placed.withoutStatusLine
    initial.copy(
      persisted = initial.persisted.copy(config = config),
      runtime = initial.runtime.copy(viewportSize = Some(size))
    )

  private def shown(state: AppState, notices: Notice*): AppState =
    notices.foldLeft(state)((current, notice) => NoticeReducer.shown(current, notice, 0L))

  private def idOf(state: AppState, notice: Notice): SurfaceId =
    state.runtime.uiSurfaces
      .collectFirst { case UiSurface(id, SurfaceContent.Notice(`notice`, _), _, _) => id }
      .getOrElse(fail(s"no surface for $notice"))

  private def layoutOf(state: AppState, size: ViewportSize = viewport): CalculatedLayout =
    LayoutEngine.calculateLayout(state, size)

  private def rectOf(state: AppState, notice: Notice, size: ViewportSize = viewport): Option[LayoutRect] =
    layoutOf(state, size).cornerOverlayStack.find(_._1 == idOf(state, notice)).map(_._2)

  private def placedNotices(state: AppState): List[SurfaceId] =
    val notices = state.runtime.uiSurfaces.collect { case UiSurface(id, _: SurfaceContent.Notice, _, _) => id }.toSet
    layoutOf(state).cornerOverlayStack.map(_._1).filter(notices.contains)

  "A notice" should "be placed across the whole window, on the bottom edge by default" in {
    val state = shown(base(NoticePlacement.Bottom, statusLine = false), saved)

    val rect = rectOf(state, saved).getOrElse(fail("the notice was not placed"))

    rect.x shouldBe 0
    rect.width shouldBe viewport.width
    rect.bottom shouldBe viewport.height
  }

  it should "sit on the top edge when notices.placement is top" in {
    val state = shown(base(NoticePlacement.Top, statusLine = false), saved)

    val rect = rectOf(state, saved).getOrElse(fail("the notice was not placed"))

    rect.x shouldBe 0
    rect.y shouldBe 0
    rect.width shouldBe viewport.width
  }

  it should "move to the other edge when the placement changes, with no notice raised again" in {
    val atBottom = shown(base(NoticePlacement.Bottom, statusLine = false), saved)
    val atTop = atBottom.copy(persisted =
      atBottom.persisted.copy(config = atBottom.persisted.config.withNoticePlacement(NoticePlacement.Top))
    )

    rectOf(atBottom, saved).map(_.y).getOrElse(fail("not placed")) should be > viewport.height / 2
    rectOf(atTop, saved).map(_.y) shouldBe Some(0)
  }

  it should "keep its content to about 120 columns on a very wide window, centred" in {
    val wide  = ViewportSize(300, 30)
    val state = shown(base(NoticePlacement.Bottom, statusLine = false, wide), saved)

    val rect = rectOf(state, saved, wide).getOrElse(fail("the notice was not placed"))

    rect.width shouldBe 120
    rect.x shouldBe (wide.width - 120) / 2
  }

  it should "use the whole width of a window narrower than the cap" in {
    val narrow = ViewportSize(60, 20)
    val state  = shown(base(NoticePlacement.Bottom, statusLine = false, narrow), saved)

    rectOf(state, saved, narrow).map(_.width) shouldBe Some(60)
  }

  "Several notices" should "show one strip, the newest, and queue the rest" in {
    val state = shown(base(NoticePlacement.Bottom, statusLine = false), saved, warning, failure)

    placedNotices(state) shouldBe List(idOf(state, failure))
  }

  it should "show a question before any newer notice" in {
    val state = shown(base(NoticePlacement.Bottom, statusLine = false), question, saved, warning)

    placedNotices(state) shouldBe List(idOf(state, question))
  }

  it should "show the newest of several questions, and the one with focus once a question has it" in {
    val older = question.copy(message = "Older question.", prompt = Some(NoticePrompt(NoticePromptId(2), List("Yes"))))
    val state = shown(base(NoticePlacement.Bottom, statusLine = false), older, question)

    placedNotices(state) shouldBe List(idOf(state, question))

    val focused = NoticeReducer.focusToggled(state)
    val stepped = NoticeReducer.focusStepped(focused, 1)
    placedNotices(stepped) shouldBe List(idOf(state, older))
  }

  it should "bring the next one up once the shown notice goes" in {
    val state = shown(base(NoticePlacement.Bottom, statusLine = false), saved, failure)
    val dismissed = state.copy(runtime =
      state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == idOf(state, failure)))
    )

    placedNotices(dismissed) shouldBe List(idOf(state, saved))
  }

  "An info or a warning" should "overlay the text and move nothing" in {
    for notice <- List(saved, warning) do
      for placement <- NoticePlacement.values.toList do
        val quiet = base(placement, statusLine = true)
        val noisy = shown(quiet, notice)

        withClue(s"$placement, ${notice.level}: ") {
          val before = layoutOf(quiet)
          val after  = layoutOf(noisy)
          after.editorPanelRect shouldBe before.editorPanelRect
          after.gutterRect shouldBe before.gutterRect
          after.tabBarRect shouldBe before.tabBarRect
        }
  }

  it should "sit above the status line at the bottom, leaving it uncovered" in {
    val state  = shown(base(NoticePlacement.Bottom, statusLine = true), saved)
    val layout = layoutOf(state)

    val gutter = layout.gutterRect.getOrElse(fail("the status line should be pinned"))
    val rect   = rectOf(state, saved).getOrElse(fail("the notice was not placed"))

    rect.bottom shouldBe gutter.y
  }

  "A question" should "push the text up from the bottom edge, so no row it refers to is hidden" in {
    val quiet = base(NoticePlacement.Bottom, statusLine = false)
    val state = shown(quiet, question)

    val rect    = rectOf(state, question).getOrElse(fail("the question was not placed"))
    val before  = layoutOf(quiet).editorPanelRect
    val pushed  = layoutOf(state).editorPanelRect
    val covered = pushed.bottom > rect.y

    covered shouldBe false
    rect.bottom shouldBe viewport.height
    pushed.y shouldBe before.y
    pushed.height shouldBe before.height - rect.height
  }

  it should "push the text down from the top edge" in {
    val quiet = base(NoticePlacement.Top, statusLine = false)
    val state = shown(quiet, question)

    val rect   = rectOf(state, question).getOrElse(fail("the question was not placed"))
    val before = layoutOf(quiet).editorPanelRect
    val pushed = layoutOf(state).editorPanelRect

    rect.y shouldBe 0
    pushed.y shouldBe before.y + rect.height
    pushed.bottom shouldBe before.bottom
  }

  it should "push the status line up so it is not covered at the bottom" in {
    val quiet = base(NoticePlacement.Bottom, statusLine = true)
    val state = shown(quiet, question)

    val rect   = rectOf(state, question).getOrElse(fail("the question was not placed"))
    val before = layoutOf(quiet).gutterRect.getOrElse(fail("the status line should be pinned"))
    val after  = layoutOf(state).gutterRect.getOrElse(fail("the status line should stay pinned"))

    rect.bottom shouldBe viewport.height
    after.bottom shouldBe rect.y
    after.y shouldBe before.y - rect.height
    after.height shouldBe before.height
  }

  it should "let the text have its rows back once it is answered" in {
    val quiet    = base(NoticePlacement.Bottom, statusLine = true)
    val answered = NoticeReducer.answered(shown(quiet, question), NoticePromptId(1), Some(0)).state

    layoutOf(answered) shouldBe layoutOf(quiet)
  }

  it should "keep the same frame whether or not a question has focus" in {
    val state                                      = shown(base(NoticePlacement.Bottom, statusLine = true), question)
    val focused                                    = NoticeReducer.focusToggled(state)
    val id                                         = idOf(state, question)
    def rectById(of: AppState): Option[LayoutRect] = layoutOf(of).cornerOverlayStack.find(_._1 == id).map(_._2)

    rectById(focused) shouldBe rectById(state)
    rectById(focused) should not be empty
    layoutOf(focused).editorPanelRect shouldBe layoutOf(state).editorPanelRect
  }

  it should "take more rows when its choices do not fit on one row with the keys that answer it" in {
    val wide   = ViewportSize(120, 30)
    val narrow = ViewportSize(50, 30)

    val onOneRow = shown(base(NoticePlacement.Bottom, statusLine = false, wide), question)
    val onTwo    = shown(base(NoticePlacement.Bottom, statusLine = false, narrow), question)

    val wideHeight   = rectOf(onOneRow, question, wide).map(_.height).getOrElse(fail("not placed"))
    val narrowHeight = rectOf(onTwo, question, narrow).map(_.height).getOrElse(fail("not placed"))
    narrowHeight should be > wideHeight
  }

  "A one-line notice with a hint and a queue behind it" should "be one line tall" in {
    val hinted = Notice(NoticeLevel.Error, "Disk is full.", hint = Some("esc dismiss"))
    val state  = shown(base(NoticePlacement.Bottom, statusLine = false), saved, hinted)

    rectOf(state, hinted).map(_.height) shouldBe Some(3)
  }

  "A question that fits on one line with its keys" should "take a row for its message and one for its choices" in {
    val wide  = ViewportSize(120, 30)
    val state = shown(base(NoticePlacement.Bottom, statusLine = false, wide), question)

    rectOf(state, question, wide).map(_.height) shouldBe Some(4)
  }

  "A strip that would take more than half the window" should "still leave the text its rows" in {
    val tiny  = ViewportSize(40, 8)
    val state = shown(base(NoticePlacement.Bottom, statusLine = false, tiny), question)

    val pushed = layoutOf(state, tiny).editorPanelRect

    pushed.height should be >= tiny.height / 2
  }
