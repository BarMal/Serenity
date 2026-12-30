package com.serenity.command

/** Getting back the copies kept behind choices that threw text away (Close Anyway, Reload, Overwrite, ...). */
object DiscardedTextCommands:

  val Label: String = "Recover Discarded Text"

  val recover: Command =
    Command.typed(
      "recover-discarded-text",
      "Open a kept copy of text you threw away.",
      CommandIntent.File(FileIntent.RecoverDiscardedText(None)),
      CommandCategory.File,
      label = Label
    )

  /** Opens the copy named `copyId` as a new untitled buffer. */
  def open(copyId: String, label: String): Command =
    Command.typed(
      s"recover-discarded-text-$copyId",
      s"Open the copy of $label as a new buffer.",
      CommandIntent.File(FileIntent.RecoverDiscardedText(Some(copyId))),
      CommandCategory.File,
      label = label
    )
