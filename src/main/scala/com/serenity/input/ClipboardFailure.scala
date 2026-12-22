package com.serenity.input

import com.serenity.state.models.{Notice, NoticeLevel, NoticeTopic}

/** Why the system clipboard could not be used. The text is still in Serenity's own clipboard whenever this is seen. */
enum ClipboardFailure:
  /** On Linux, with no window to own the clipboard and no tool installed to reach it. */
  case NoTool

  case ToolFailed(command: String, reason: String)

  case SystemUnavailable(reason: String)

  /** Over the size the terminal's OSC 52 clipboard is sent. */
  case TooLargeForTerminal

object ClipboardFailure:

  private val InstallHint = "Install wl-clipboard, xclip or xsel"

  def copyNotice(failure: ClipboardFailure): Notice =
    warning(s"Copied inside Serenity only: ${cause(failure, "to copy to other apps")}.")

  def pasteNotice(failure: ClipboardFailure): Notice =
    warning(s"Pasted what was last copied in Serenity: ${cause(failure, "to paste from other apps")}.")

  private def cause(failure: ClipboardFailure, purpose: String): String =
    failure match
      case NoTool                      => s"no clipboard tool was found. $InstallHint $purpose"
      case ToolFailed(command, reason) => s"$command $reason"
      case SystemUnavailable(reason)   => s"the system clipboard is unavailable ($reason)"
      case TooLargeForTerminal         => "the text is too large to send to your terminal's clipboard"

  private def warning(message: String): Notice =
    Notice(NoticeLevel.Warning, message, topic = Some(NoticeTopic.Clipboard))
