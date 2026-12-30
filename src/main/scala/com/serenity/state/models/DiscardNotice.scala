package com.serenity.state.models

/** What the user hears about the copy kept behind a choice that threw text away: only at that moment, never otherwise.
  */
object DiscardNotice:

  val RecoverHint: String = "Recover Discarded Text gets it back"

  def kept(label: String): Notice =
    Notice(NoticeLevel.Info, s"Kept a copy of $label", hint = Some(RecoverHint))

  /** Losing text is never the fallback: when no copy could be kept, nothing was discarded. */
  def notKept(label: String, error: Throwable): Notice =
    Notice(
      NoticeLevel.Error,
      s"Couldn't keep a copy of $label, so nothing was discarded: ${FileFailureNotice.cause(error)}.",
      hint = Some(FileFailureNotice.Dismiss)
    )
