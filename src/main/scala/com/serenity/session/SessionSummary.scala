package com.serenity.session

import java.nio.file.{Files, Path, Paths}

import com.serenity.state.models.{BufferId, StartupPageContent}

/** What the start page shows about the saved session, read from the decoded session without restoring it: restoring
  * reads every document's file, and the start page needs none of their text (#2422).
  */
final case class SessionSummary(
    recentFiles: List[Path],
    recentFolders: List[Path],
    resumeIdentifier: String,
    unsavedCount: Int,
    // The session names the old default theme, so it opens in the new one.
    movesToDefaultTheme: Boolean = false
)

object SessionSummary:

  /** Blocking. Whether a restore could read the document file at `path`. */
  val readable: Path => Boolean = path => Files.isRegularFile(path) && Files.isReadable(path)

  /** The facts a restore of `state` would show. `loads` answers whether the restore would read a document's file; for a
    * file it could not read, a restore keeps what the session recorded, as this does.
    */
  def of(state: SessionState, loads: Path => Boolean): SessionSummary =
    val buffers  = state.buffers.map(buffer => BufferId(buffer.id) -> buffer).toMap
    val layout   = SessionLayout.restore(state.layout, Some(buffers.keySet)).layout
    val filePath = (id: BufferId) => buffers.get(id).flatMap(_.filePath).map(Paths.get(_))
    val activeFile =
      layout.activeEditorPaneId.flatMap(layout.editorPanes.get).flatMap(_.bufferId).flatMap(filePath)
    val order = SessionState.restoredBufferOrder(state, buffers.view.mapValues(_.hidden).toMap)
    SessionSummary(
      recentFiles = state.recentFiles.map(Path.of(_)),
      recentFolders = state.recentFolders.map(Path.of(_)),
      resumeIdentifier = StartupPageContent.resumeIdentifier(activeFile, order.flatMap(filePath).headOption),
      unsavedCount = state.buffers.count(hasUnsavedChanges(_, loads)),
      movesToDefaultTheme = state.movesToDefaultTheme
    )

  // Mirrors SessionBuffer.toBufferIO, then Buffer.hasUnsavedChanges: a document whose session kept no text of its own
  // is read from its file, and a document read from its file is clean.
  private def hasUnsavedChanges(buffer: SessionBuffer, loads: Path => Boolean): Boolean =
    val recordedDirty = buffer.isDirty && !(buffer.unsavedContent.isEmpty && buffer.richTextDocument.isDefined)
    val readFromFile =
      buffer.filePath.exists(path => !(buffer.isDirty && buffer.unsavedContent.isDefined) && loads(Paths.get(path)))
    val dirty = recordedDirty && !readFromFile
    !buffer.hidden && (dirty || (buffer.filePath.isEmpty && !buffer.isNewEmpty))
