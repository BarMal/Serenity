package com.serenity.command

import com.serenity.state.models.BufferId

/** What Browse Versions can be asked to do (#1208). The buffer is the one browsed, fixed when the picker opened, so a
  * choice acts on it even if focus has moved since.
  */
enum VersionsIntent:
  case Browse
  case Preview(bufferId: BufferId, versionId: String)
  case Restore(bufferId: BufferId, versionId: String)
  case ClosePreview

/** Getting back an earlier version of the document being edited. */
object VersionHistoryCommands:

  val Label: String = "Browse Versions"

  val browse: Command =
    Command.typed(
      "browse-versions",
      "List the kept versions of this document, to look at or restore one.",
      CommandIntent.File(FileIntent.Versions(VersionsIntent.Browse)),
      CommandCategory.File,
      label = Label
    )

  /** Puts the version `versionId` into buffer `bufferId`, as one undoable edit. */
  def restore(bufferId: BufferId, versionId: String, label: String): Command =
    Command.typed(
      s"restore-version-$versionId",
      s"Restore the version from $label.",
      CommandIntent.File(FileIntent.Versions(VersionsIntent.Restore(bufferId, versionId))),
      CommandCategory.File,
      label = label
    )

  /** Closes the read-only preview: what dismissing the picker runs. */
  val closePreview: Command =
    Command.typed(
      "close-version-preview",
      "Close the version preview.",
      CommandIntent.File(FileIntent.Versions(VersionsIntent.ClosePreview)),
      CommandCategory.File
    )

  /** Shows the version `versionId` beside the picker, read-only. */
  def preview(bufferId: BufferId, versionId: String): Command =
    Command.typed(
      s"preview-version-$versionId",
      "Show this version, read-only.",
      CommandIntent.File(FileIntent.Versions(VersionsIntent.Preview(bufferId, versionId))),
      CommandCategory.File
    )
