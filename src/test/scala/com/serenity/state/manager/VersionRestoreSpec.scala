package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.io.DocumentRevision
import com.serenity.richtext.RichTextDocument
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, ReducerResult, UndoEffect}
import com.serenity.state.undo.{EditGrouping, HistoryEntry}
import com.serenity.text.LineEnding
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Restoring a version puts its text into the buffer as one undoable edit: the file itself, its revision and how it
  * saves stay the buffer's own, and nothing is saved.
  */
class VersionRestoreSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(3)
  private val path     = Path.of("/novel/chapter.md")

  private def stateWith(buffer: Buffer): AppState =
    AppState.initial.copy(persisted = AppState.initial.persisted.copy(buffers = Map(bufferId -> buffer)))

  private val current: Buffer =
    val buffer = Buffer.fromString(bufferId, "Today's chapter, rewritten.")
    buffer.copy(document =
      buffer.document.copy(
        filePath = Some(path),
        revision = Some(DocumentRevision("on-disk")),
        savedGeneration = 4,
        lineEnding = LineEnding.Crlf
      )
    )

  private def versionOf(text: String, richText: Option[RichTextDocument] = None): Buffer =
    val buffer = Buffer.fromString(BufferId(-1), text)
    buffer.copy(
      document = buffer.document.copy(filePath = Some(path)),
      richText = buffer.richText.withSyncedDocument(richText, buffer.document.contentVersion)
    )

  private def restoredBuffer(result: ReducerResult): Buffer = result.state.persisted.buffers(bufferId)

  "Restoring a version" should "put the version's text into the buffer and leave it to be saved" in {
    val restored = restoredBuffer(VersionRestore.restored(stateWith(current), bufferId, versionOf("Yesterday's.")))

    restored.document.content.collect() shouldBe "Yesterday's."
    restored.document.isDirty shouldBe true
  }

  it should "keep the buffer's file, revision, saved generation and line ending" in {
    val restored = restoredBuffer(VersionRestore.restored(stateWith(current), bufferId, versionOf("Yesterday's.")))

    restored.document.filePath shouldBe Some(path)
    restored.document.revision shouldBe Some(DocumentRevision("on-disk"))
    restored.document.savedGeneration shouldBe 4
    restored.document.lineEnding shouldBe LineEnding.Crlf
    restored.document.contentVersion should be > current.document.contentVersion
  }

  it should "record the buffer as it stood before, as one undo step" in {
    val result = VersionRestore.restored(stateWith(current), bufferId, versionOf("Yesterday's."))

    val recorded = result.effects.collect {
      case AppEffect.Undo(UndoEffect.RecordBoundary(entry, grouping)) => (entry, grouping)
    }
    recorded.map(_._2) shouldBe List(EditGrouping.Standalone)
    recorded.map(_._1).collect {
      case HistoryEntry.BufferEdit(id, _, snapshot)      => (id, snapshot.content.collect())
      case HistoryEntry.DetachedBufferEdit(id, snapshot) => (id, snapshot.content.collect())
    } shouldBe List((bufferId, "Today's chapter, rewritten."))
  }

  it should "bring the version's formatting with its text" in {
    val formatted = RichTextDocument.fromPlainText("Yesterday's.")

    val restored =
      restoredBuffer(VersionRestore.restored(stateWith(current), bufferId, versionOf("Yesterday's.", Some(formatted))))

    restored.richText.richTextDocument shouldBe Some(formatted)
    restored.richTextInSync shouldBe true
  }

  it should "leave the state alone when the buffer has gone" in {
    val state  = stateWith(current).copy(persisted = AppState.initial.persisted)
    val result = VersionRestore.restored(state, bufferId, versionOf("Yesterday's."))

    result.state shouldBe state
    result.effects shouldBe empty
  }

end VersionRestoreSpec
