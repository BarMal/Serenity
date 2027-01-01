package com.serenity.command

import com.serenity.project.ProjectPresence

/** Why a command that belongs in this mode and frontend ([[CommandScope]]) still can't run right now. Unlike an
  * out-of-scope command it stays offered, greyed out with this reason, so it can still be found.
  */
object CommandPrerequisites:

  val NoProjectDetected: String = "No project detected."
  val NoQuestion: String        = "No notice is asking a question."
  val NoDocument: String        = "No document is open."

  def unmetReason(command: Command, context: CommandRunnerContext): Option[String] =
    command.intent match
      case CommandIntent.Project(intent) => projectReason(intent, context.projectPresence)
      case CommandIntent.View(ViewIntent.SetAppMode(mode)) if context.editingContext.exists(_.mode == mode) =>
        Some(s"Already in ${mode.configKey} mode.")
      case CommandIntent.View(ViewIntent.FocusNotice) if !context.noticeQuestionOpen => Some(NoQuestion)
      case intent if actsOnDocument(intent) && !context.documentOpen                 => Some(NoDocument)
      case _                                                                         => None

  /** Dialogs that have nothing to act on without a document: finding and replacing in it, going to one of its lines,
    * and pasting into it.
    */
  private def actsOnDocument(intent: CommandIntent): Boolean =
    intent match
      case CommandIntent.Edit(
            EditIntent.FindInCurrentFile | EditIntent.FindAllInCurrentFile | EditIntent.ReplaceInCurrentFile |
            EditIntent.ReplaceAllInCurrentFile | EditIntent.ChoosePasteFromHistory
          ) =>
        true
      case CommandIntent.Navigation(NavigationIntent.OpenGotoLine) => true
      case _                                                       => false

  private def projectReason(intent: ProjectIntent, presence: ProjectPresence): Option[String] =
    intent match
      case ProjectIntent.RunProjectTask(_) =>
        presence match
          case ProjectPresence.NotDetected                          => Some(NoProjectDetected)
          case ProjectPresence.Detected | ProjectPresence.Unchecked => None
      case ProjectIntent.CancelProjectTask => None
