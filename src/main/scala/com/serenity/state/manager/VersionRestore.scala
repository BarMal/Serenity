package com.serenity.state.manager

import com.serenity.state.models.{AppState, Buffer, BufferId, PaneId}
import com.serenity.state.reducers.{AppEffect, EditorEditSupport, ReducerResult, UndoEffect}
import com.serenity.state.undo.{BufferSnapshot, EditGrouping, HistoryEntry}

/** Putting a kept version's text into its buffer (#1208). */
private[manager] object VersionRestore:

  /** The buffer `bufferId` holding `version`'s text and formatting, as one undoable edit: one Undo brings back exactly
    * what it held. The file, its revision and how it is saved (encoding, line ending, indentation) stay the buffer's,
    * and nothing is saved, so the buffer is left changed.
    */
  def restored(state: AppState, bufferId: BufferId, version: Buffer): ReducerResult =
    state.persisted.buffers.get(bufferId).fold(ReducerResult.noEffects(state)) { current =>
      val before = current.document
      val document =
        version.document
          .replacingContentOf(before)
          .copy(
            filePath = before.filePath,
            isDirty = true,
            language = before.language,
            lineEnding = before.lineEnding,
            encoding = before.encoding,
            hasBom = before.hasBom,
            revision = before.revision,
            savedGeneration = before.savedGeneration,
            mixedLineEndings = before.mixedLineEndings,
            mixedNoticePending = before.mixedNoticePending,
            indentation = before.indentation,
            openings = before.openings
          )
      val restored = current
        .copy(
          document = document,
          richText = version.richText.withSyncedDocument(version.richText.richTextDocument, document.contentVersion),
          annotations =
            EditorEditSupport.adjustAnnotationsAcrossReplacement(current.annotations, before.content, document.content)
        )
        .clampedToContent
      val entry = paneShowing(state, bufferId).fold[HistoryEntry](
        HistoryEntry.DetachedBufferEdit(bufferId, BufferSnapshot.fromBuffer(current))
      )(paneId => HistoryEntry.BufferEdit(bufferId, paneId, BufferSnapshot.fromBuffer(current)))
      ReducerResult(
        state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers.updated(bufferId, restored))),
        List(AppEffect.Undo(UndoEffect.RecordBoundary(entry, EditGrouping.Standalone)))
      )
    }

  /** The active pane when it shows the buffer, else any pane that does. */
  private def paneShowing(state: AppState, bufferId: BufferId): Option[PaneId] =
    val layout = state.persisted.layout
    layout.activeEditorPaneId
      .filter(id => layout.editorPanes.get(id).exists(_.bufferId.contains(bufferId)))
      .orElse(layout.editorPanes.collectFirst { case (id, pane) if pane.bufferId.contains(bufferId) => id })
