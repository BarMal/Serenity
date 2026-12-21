package com.serenity.state.reducers

import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A question notice takes the keyboard only when asked to: `NoticeReducer.focusToggled` is what the focus-notice
  * command does, and it is a toggle so the same key that enters the question also leaves it without answering.
  */
class NoticeFocusSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val firstId  = NoticePromptId(1)
  private val secondId = NoticePromptId(2)
  private val editor   = AppState.initial.persisted.focus

  private def question(id: NoticePromptId): Notice =
    Notice(NoticeLevel.Info, s"Question ${id.value}", prompt = Some(NoticePrompt(id, List("Yes", "No"))))

  private val withOne: AppState = NoticeReducer.shown(AppState.initial, question(firstId), 0L)
  private val withTwo: AppState = NoticeReducer.shown(withOne, question(secondId), 0L)

  private def surfaceOf(state: AppState, id: NoticePromptId): SurfaceId =
    state.runtime.uiSurfaces
      .find(_.content match
        case SurfaceContent.Notice(notice, _) => notice.prompt.exists(_.id == id)
        case _                                => false)
      .map(_.id)
      .getOrElse(fail(s"no surface for question ${id.value}"))

  private def highlight(state: AppState, id: NoticePromptId): Option[Int] =
    NoticeReducer.visible(state).flatMap(_.prompt).find(_.id == id).flatMap(_.highlighted)

  "A question that is shown" should "leave focus where it was" in {
    withOne.persisted.focus shouldBe editor
    withTwo.persisted.focus shouldBe editor
    withOne.activeSurface shouldBe None
  }

  "Toggling focus" should "do nothing while no question is shown" in {
    val bare = NoticeReducer.shown(AppState.initial, Notice(NoticeLevel.Error, "Couldn't save."), 0L)

    NoticeReducer.focusToggled(bare) should be theSameInstanceAs bare
    val initial = AppState.initial
    NoticeReducer.focusToggled(initial) should be theSameInstanceAs initial
  }

  it should "focus the newest question, with its first action highlighted so Enter answers at once" in {
    val focused = NoticeReducer.focusToggled(withTwo)

    focused.persisted.focus shouldBe Focus.Surface(surfaceOf(withTwo, secondId))
    highlight(focused, secondId) shouldBe Some(0)
    highlight(focused, firstId) shouldBe None
  }

  it should "keep a highlight the user already chose" in {
    val chosen = NoticeReducer.highlighted(withOne, firstId, -1)

    highlight(NoticeReducer.focusToggled(chosen), firstId) shouldBe Some(1)
  }

  it should "leave focus, with the question still open and unanswered, when toggled again" in {
    val left = NoticeReducer.focusToggled(NoticeReducer.focusToggled(withOne))

    left.persisted.focus shouldBe editor
    NoticeReducer.visible(left).flatMap(_.prompt).map(_.id) shouldBe List(firstId)
  }

  "Stepping between questions" should "move focus to the next question and wrap" in {
    val onSecond = NoticeReducer.focusToggled(withTwo)
    val onFirst  = NoticeReducer.focusStepped(onSecond, -1)

    onFirst.persisted.focus shouldBe Focus.Surface(surfaceOf(withTwo, firstId))
    highlight(onFirst, firstId) shouldBe Some(0)
    NoticeReducer.focusStepped(onFirst, -1).persisted.focus shouldBe Focus.Surface(surfaceOf(withTwo, secondId))
  }

  it should "do nothing with a single question" in {
    val focused = NoticeReducer.focusToggled(withOne)

    NoticeReducer.focusStepped(focused, 1) should be theSameInstanceAs focused
  }

  it should "still return to the earlier focus once the question it stopped on is answered" in {
    val stepped = NoticeReducer.focusStepped(NoticeReducer.focusToggled(withTwo), -1)

    NoticeReducer.answered(stepped, firstId, Some(0)).state.persisted.focus shouldBe editor
  }

  "Answering a question that is not focused" should "leave focus where it was" in {
    NoticeReducer.answered(withTwo, firstId, Some(0)).state.persisted.focus shouldBe editor
  }
