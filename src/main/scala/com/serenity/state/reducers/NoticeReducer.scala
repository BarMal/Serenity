package com.serenity.state.reducers

import com.serenity.command.Command
import com.serenity.lsp.LspEffect
import com.serenity.state.models.*

/** Notices (#1717): floating surfaces shown on the notice strip along the top or the bottom of the window, that never
  * take focus on their own. `FocusScopes` already closes an unfocused peek on Escape and lets every other key through,
  * so a notice only needs the peek focus policy -- and, unlike a peek, it outlives the next key press.
  */
object NoticeReducer:

  /** More than this and the oldest goes: the strip shows one and counts the rest, so a long queue is noise. */
  val MaxShown: Int = 3

  /** `notice` on the strip, replacing an older notice on its topic; one that dismisses itself leaves once [[expired]]
    * is given a time `autoDismissAfter` past `nowNanos`. A question does not take focus on appearing, so typing goes on
    * to the editor until [[focusToggled]]; it is never pushed out by the notices that follow it: its asker waits for an
    * answer.
    */
  def shown(state: AppState, notice: Notice, nowNanos: Long): AppState =
    val (withId, surfaceId) = state.allocateSurfaceId
    val expiresAt           = notice.autoDismissAfter.map(after => nowNanos + after.toNanos)
    val surface = UiSurface(
      id = surfaceId,
      content = SurfaceContent.Notice(notice, expiresAt),
      presentation = SurfacePresentation.Floating(None, SurfacePlacement.Strip)
    )
    val kept =
      withId.runtime.uiSurfaces.filterNot(existing => notice.topic.exists(topic => topicOf(existing).contains(topic)))
    val excess   = (kept.count(isNotice) - (MaxShown - 1)).max(0)
    val overflow = kept.filter(isNotice).filterNot(isPrompt).take(excess).map(_.id).toSet
    withSurfaces(withId, kept.filterNot(existing => overflow.contains(existing.id)) :+ surface)

  /** Removes the notices whose time is up by `nowNanos`; the same instance when there are none. */
  def expired(state: AppState, nowNanos: Long): AppState =
    def timeIsUp(surface: UiSurface): Boolean =
      surface.content match
        case SurfaceContent.Notice(_, Some(expiresAt)) => expiresAt <= nowNanos
        case _                                         => false
    without(state, timeIsUp)

  def withoutTopic(state: AppState, topic: NoticeTopic): AppState =
    without(state, topicOf(_).contains(topic))

  /** Moves the highlight of question `id` by `step` actions, wrapping; from nothing highlighted, forwards lands on the
    * first action and backwards on the last.
    */
  def highlighted(state: AppState, id: NoticePromptId, step: Int): AppState =
    promptSurface(state, id).filter((_, _, prompt) => prompt.actions.nonEmpty).fold(state) {
      (surface, notice, prompt) =>
        val count = prompt.actions.size
        val target =
          prompt.highlighted.fold(if step >= 0 then 0 else count - 1)(current => Math.floorMod(current + step, count))
        val content =
          SurfaceContent.Notice(notice.copy(prompt = Some(prompt.copy(highlighted = Some(target)))), expiresAt(surface))
        withSurfaces(
          state,
          state.runtime.uiSurfaces
            .map(existing => if existing.id == surface.id then existing.copy(content = content) else existing)
        )
    }

  /** The focus-notice command: focuses the newest question with its first action highlighted, so Enter answers at once;
    * from a focused question it leaves focus without answering. The same instance when no question is shown.
    */
  def focusToggled(state: AppState): AppState =
    if focusedQuestion(state).isDefined then unfocused(state)
    else
      questions(state).lastOption.fold(state)(question =>
        focusedOn(state, question._3, _.pushFocus(Focus.Surface(question._1.id)))
      )

  /** Focuses the question on surface `id`, as a click on it does; the same instance if it is not one or already is. */
  def focusedOnSurface(state: AppState, id: SurfaceId): AppState =
    questions(state).find(_._1.id == id) match
      case Some((surface, _, prompt)) if state.persisted.focus != Focus.Surface(surface.id) =>
        focusedOn(state, prompt, _.pushFocus(Focus.Surface(surface.id)))
      case _ => state

  /** Leaves a focused question without answering it; the same instance when none has focus. */
  def unfocused(state: AppState): AppState =
    if focusedQuestion(state).isDefined then state.popFocus else state

  /** Moves focus to the question `step` places on from the focused one, wrapping; the focus history is kept, so
    * answering still returns to where focus was before the first question. The same instance with fewer than two.
    */
  def focusStepped(state: AppState, step: Int): AppState =
    val all = questions(state)
    focusedQuestion(state).map(focused => all.indexWhere(_._1.id == focused._1.id)).filter(_ >= 0) match
      case Some(index) if all.size > 1 =>
        val target = all(Math.floorMod(index + step, all.size))
        focusedOn(
          state,
          target._3,
          moved => moved.copy(persisted = moved.persisted.copy(focus = Focus.Surface(target._1.id)))
        )
      case _ => state

  private def questions(state: AppState): List[(UiSurface, Notice, NoticePrompt)] =
    state.runtime.uiSurfaces.flatMap { surface =>
      surface.content match
        case SurfaceContent.Notice(notice, _) => notice.prompt.map(prompt => (surface, notice, prompt))
        case _                                => None
    }

  private def focusedQuestion(state: AppState): Option[(UiSurface, Notice, NoticePrompt)] =
    questions(state).find((surface, _, _) => state.persisted.focus == Focus.Surface(surface.id))

  private def focusedOn(
    state: AppState,
    prompt: NoticePrompt,
    moveFocus: AppState => AppState
  ): AppState =
    val withHighlight = if prompt.highlighted.isDefined then state else highlighted(state, prompt.id, 1)
    moveFocus(withHighlight)

  /** Closes question `id` with the user's `choice` -- an action's index, or `None` for a dismissal. A language server's
    * question tells the server, which holds the request waiting; a question the app asked runs the command the chosen
    * action carries, if any. A question already closed changes nothing.
    */
  def answered(state: AppState, id: NoticePromptId, choice: Option[Int]): ReducerResult =
    promptSurface(state, id).fold(ReducerResult.noEffects(state)) { (_, _, prompt) =>
      val valid  = choice.filter(prompt.actions.indices.contains)
      val closed = withoutPrompt(state, id)
      id.asker match
        case PromptAsker.LanguageServer =>
          ReducerResult(
            closed,
            List(AppEffect.LspQueue(LspQueueEffect.Enqueue(LspEffect.MessageRequestAnswered(id, valid))))
          )
        case PromptAsker.App =>
          val questions = state.runtime.appQuestions
          ReducerResult(
            closed.copy(runtime = closed.runtime.copy(appQuestions = questions.closed(id))),
            valid.flatMap(questions.commandFor(id, _)).map(AppEffect.ExecuteCommand(_)).toList
          )
    }

  /** Asks the user a question of the app's own: `message`, with `choices` as its actions, each running its command if
    * it has one. Like any question it waits for its answer and does not take focus.
    */
  def asked(
    state: AppState,
    level: NoticeLevel,
    message: String,
    choices: List[(String, Option[Command])],
    nowNanos: Long
  ): AppState =
    val (questions, id) = state.runtime.appQuestions.asked(choices.map(_._2))
    val recorded        = state.copy(runtime = state.runtime.copy(appQuestions = questions))
    shown(recorded, Notice(level, message, prompt = Some(NoticePrompt(id, choices.map(_._1)))), nowNanos)

  /** Closes question `id` because its asker stopped waiting, so there is nobody left to tell. */
  def withdrawn(state: AppState, id: NoticePromptId): AppState =
    if promptSurface(state, id).isDefined then
      val closed = withoutPrompt(state, id)
      closed.copy(runtime = closed.runtime.copy(appQuestions = closed.runtime.appQuestions.closed(id)))
    else state

  /** The notices on screen, oldest first. */
  def visible(state: AppState): List[Notice] =
    state.runtime.uiSurfaces.collect { case UiSurface(_, SurfaceContent.Notice(notice, _), _, _) => notice }

  private def promptSurface(state: AppState, id: NoticePromptId): Option[(UiSurface, Notice, NoticePrompt)] =
    state.runtime.uiSurfaces.view.flatMap { surface =>
      surface.content match
        case SurfaceContent.Notice(notice, _) =>
          notice.prompt.filter(_.id == id).map(prompt => (surface, notice, prompt))
        case _ => None
    }.headOption

  private def withoutPrompt(state: AppState, id: NoticePromptId): AppState =
    val closing = promptSurface(state, id).map(_._1.id)
    val closed  = without(state, surface => closing.contains(surface.id))
    if closing.exists(surfaceId => state.persisted.focus == Focus.Surface(surfaceId)) then closed.popFocus else closed

  private def expiresAt(surface: UiSurface): Option[Long] =
    surface.content match
      case SurfaceContent.Notice(_, expiresAt) => expiresAt
      case _                                   => None

  private def without(state: AppState, remove: UiSurface => Boolean): AppState =
    if state.runtime.uiSurfaces.exists(remove) then withSurfaces(state, state.runtime.uiSurfaces.filterNot(remove))
    else state

  private def withSurfaces(state: AppState, surfaces: List[UiSurface]): AppState =
    state.copy(runtime = state.runtime.copy(uiSurfaces = surfaces))

  private def topicOf(surface: UiSurface): Option[NoticeTopic] =
    surface.content match
      case SurfaceContent.Notice(notice, _) => notice.topic
      case _                                => None

  private def isPrompt(surface: UiSurface): Boolean =
    surface.content match
      case SurfaceContent.Notice(notice, _) => notice.prompt.isDefined
      case _                                => false

  private def isNotice(surface: UiSurface): Boolean =
    surface.content match
      case SurfaceContent.Notice(_, _) => true
      case _                           => false
