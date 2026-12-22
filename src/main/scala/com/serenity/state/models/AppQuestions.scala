package com.serenity.state.models

import com.serenity.command.Command

/** The questions the app has asked on the notice strip and not yet had answered (#2628): what each action runs, by
  * position, and the number the next question takes. A [[NoticePrompt]] holds only labels; what an answer does lives
  * here, beside the state it acts on.
  */
final case class AppQuestions(open: Map[NoticePromptId, List[Option[Command]]] = Map.empty, nextNumber: Long = 1L):

  /** A new question's id, and these questions with it recorded as running `runs`. */
  def asked(runs: List[Option[Command]]): (AppQuestions, NoticePromptId) =
    val id = NoticePromptId(nextNumber, PromptAsker.App)
    (AppQuestions(open.updated(id, runs), nextNumber + 1), id)

  /** The command `choice` runs on question `id`, if the question is open and the action runs one. */
  def commandFor(id: NoticePromptId, choice: Int): Option[Command] =
    open.get(id).flatMap(_.lift(choice)).flatten

  def closed(id: NoticePromptId): AppQuestions =
    if open.contains(id) then copy(open = open.removed(id)) else this
