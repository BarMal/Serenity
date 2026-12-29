package com.serenity.state.manager

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import com.serenity.config.{AppConfig, AppMode}
import com.serenity.io.FileManager
import com.serenity.lsp.LspEffect
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.session.{SessionManager, SessionPersistence, SessionSaveTrigger}
import com.serenity.state.models.*
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Exercises [[StateManagerFilePersistence]] on its own (#1442): a real `FileManager` writing to a temp directory, a
  * [[SessionPersistence]] double recording save triggers instead of touching disk, and a real [[LspEffectQueue]] so
  * `refreshLspBindingAfterSaveAs`'s open/close bookkeeping can be observed directly.
  */
class StateManagerFilePersistenceSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val LspHangBound = 20.seconds

  final private class RecordingSessionPersistence(triggers: Ref[IO, List[SessionSaveTrigger]], root: Path)
      extends SessionPersistence(
        SessionManager.create(root, AppThemeManager.create, NoOpLogger.impl[IO], SessionManager.SessionPolicy()),
        SessionManager.SessionPolicy()
      ):
    override def maybeSaveSession(appState: AppState, trigger: SessionSaveTrigger): IO[Unit] =
      triggers.update(_ :+ trigger)

  final private class Harness(
      val stateRef: Ref[IO, AppState],
      val sessionTriggers: Ref[IO, List[SessionSaveTrigger]],
      val lspQueue: LspEffectQueue,
      val persistence: StateManagerFilePersistence
  ):
    def currentState: AppState = stateRef.get.unsafeRunSync()

    /** The next queued LSP effect, waiting for it as long as the hang bound; a save has finished enqueuing before it
      * returns, so on a working build this does not wait at all.
      */
    def nextLspEffect(): LspEffect =
      lspQueue.stream.take(1).compile.lastOrError.timeout(LspHangBound).unsafeRunSync()

    /** Everything queued so far, found by queueing [[LspEffect.ReleaseAll]] behind it: the queue is FIFO, so the
      * sentinel arriving says nothing else is ahead of it, with no window to guess at.
      */
    def queuedLspEffects(): List[LspEffect] =
      (lspQueue.enqueue(LspEffect.ReleaseAll) >>
        lspQueue.stream.takeWhile(_ != LspEffect.ReleaseAll).compile.toList.timeout(LspHangBound)).unsafeRunSync()

  private def harness(initialState: AppState): Harness =
    val modelRefVar = ModelViews.modelOf(initialState).unsafeRunSync()
    val stateRefVar = ModelViews.appRef(modelRefVar)
    val operations  = acquire(StateManagerOperationBoundary.create(modelRefVar, NoOpLogger.impl[IO])).unsafeRunSync()
    val sessionRoot = TestTemp.directory("file-persistence-spec")
    val triggersVar = Ref.of[IO, List[SessionSaveTrigger]](Nil).unsafeRunSync()
    val lspQueueVar = LspEffectQueue.create.unsafeRunSync()
    val sessionPersistence = new RecordingSessionPersistence(triggersVar, sessionRoot)

    new Harness(
      stateRefVar,
      triggersVar,
      lspQueueVar,
      new StateManagerFilePersistence(
        stateRefVar.get,
        (next, fallback) => operations.dispatcher.ensureOn(operations.modelCommit.commitState(next, fallback)),
        new FileManager(),
        sessionPersistence,
        NoOpLogger.impl[IO],
        lspQueueVar,
        operations.fileLanes,
        operations.showNotice,
        TestDiscardedCopies.fresh()
      )
    )

  // Results are committed through validation (#1671), so the fixture must be a state validation accepts.
  private def stateWithBuffer(buffer: Buffer): AppState =
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(buffers = AppState.initial.persisted.buffers + (buffer.id -> buffer)),
      runtime = AppState.initial.runtime.copy(nextBufferId = BufferId(buffer.id.value + 1))
    )

  "saveExistingBuffer" should "write the buffer's content to its existing file path and update state with the saved buffer" in {
    val path = TestTemp.file("existing", ".txt")
    Files.writeString(path, "old content")
    val bufferId = BufferId(1)
    val buffer = Buffer
      .fromString(bufferId, "new content")
      .copy(document = Buffer.fromString(bufferId, "new content").document.copy(filePath = Some(path), isDirty = true))
    val h = harness(stateWithBuffer(buffer))

    h.persistence.saveExistingBuffer(bufferId).unsafeRunSync()

    Files.readString(path) shouldBe "new content"
    h.currentState.persisted.buffers(bufferId).document.isDirty shouldBe false
  }

  it should "trigger a file-change session save after a successful save" in {
    val path     = TestTemp.file("existing", ".txt")
    val bufferId = BufferId(1)
    val buffer =
      Buffer
        .fromString(bufferId, "x")
        .copy(document = Buffer.fromString(bufferId, "x").document.copy(filePath = Some(path)))
    val h = harness(stateWithBuffer(buffer))

    h.persistence.saveExistingBuffer(bufferId).unsafeRunSync()

    h.sessionTriggers.get.unsafeRunSync() shouldBe List(SessionSaveTrigger.FileChange)
  }

  it should "no-op for a buffer that has never been saved to a path" in {
    val bufferId = BufferId(1)
    val buffer   = Buffer.fromString(bufferId, "x")
    val before   = stateWithBuffer(buffer)
    val h        = harness(before)

    h.persistence.saveExistingBuffer(bufferId).unsafeRunSync()

    h.currentState shouldBe before
    h.sessionTriggers.get.unsafeRunSync() shouldBe Nil
  }

  it should "no-op for a buffer id that isn't tracked" in {
    val before = AppState.initial
    val h      = harness(before)

    h.persistence.saveExistingBuffer(BufferId(999)).unsafeRunSync()

    h.currentState shouldBe before
  }

  "forceSaveExistingBuffer" should "overwrite the file even though its on-disk content changed since the buffer's captured revision (#1623)" in {
    val path = TestTemp.file("force-save", ".txt")
    Files.writeString(path, "original")
    val bufferId = BufferId(1)
    val opened   = new FileManager().loadFile(path, bufferId).unsafeRunSync()

    // Simulate another program changing the file after Serenity opened it.
    Files.writeString(path, "changed externally")

    val edited =
      opened.copy(document = opened.document.copy(content = com.serenity.rope.Rope("my edit"), isDirty = true))
    val h = harness(stateWithBuffer(edited))

    h.persistence.forceSaveExistingBuffer(bufferId).unsafeRunSync()

    Files.readString(path) shouldBe "my edit"
    h.currentState.persisted.buffers(bufferId).document.isDirty shouldBe false
  }

  "reloadBuffer" should "replace the buffer's content with what is on disk, discarding local edits" in {
    val path = TestTemp.file("reload", ".txt")
    Files.writeString(path, "original")
    val bufferId = BufferId(1)
    val opened   = new FileManager().loadFile(path, bufferId).unsafeRunSync()

    Files.writeString(path, "changed externally")
    val edited =
      opened.copy(document = opened.document.copy(content = com.serenity.rope.Rope("my edit"), isDirty = true))
    val h = harness(stateWithBuffer(edited))

    h.persistence.reloadBuffer(bufferId).unsafeRunSync()

    h.currentState.persisted.buffers(bufferId).document.content.collect() shouldBe "changed externally"
    h.currentState.persisted.buffers(bufferId).document.isDirty shouldBe false
  }

  it should "no-op for a buffer id that isn't tracked" in {
    val before = AppState.initial
    val h      = harness(before)

    h.persistence.reloadBuffer(BufferId(999)).unsafeRunSync()

    h.currentState shouldBe before
  }

  "saveBufferAs" should "write the buffer to the new path, update state, and remember it as a recent file" in {
    val newPath  = TestTemp.file("save-as", ".txt")
    val bufferId = BufferId(1)
    val buffer   = Buffer.fromString(bufferId, "hello")
    val h        = harness(stateWithBuffer(buffer))

    h.persistence.saveBufferAs(bufferId, newPath).unsafeRunSync()

    Files.readString(newPath) shouldBe "hello"
    h.currentState.persisted.buffers(bufferId).document.filePath shouldBe Some(newPath)
    h.currentState.persisted.recentFiles shouldBe List(newPath)
    h.currentState.persisted.recentFilesByMode.getOrElse(AppMode.Code, Nil) shouldBe List(newPath)
  }

  it should "move a path to the front of recentFiles rather than duplicate it" in {
    val pathA    = TestTemp.file("recent-a", ".txt")
    val pathB    = TestTemp.file("recent-b", ".txt")
    val bufferId = BufferId(1)
    val buffer   = Buffer.fromString(bufferId, "x")
    val h        = harness(stateWithBuffer(buffer))

    h.persistence.saveBufferAs(bufferId, pathA).unsafeRunSync()
    h.persistence.saveBufferAs(bufferId, pathB).unsafeRunSync()
    h.persistence.saveBufferAs(bufferId, pathA).unsafeRunSync()

    h.currentState.persisted.recentFiles shouldBe List(pathA, pathB)
  }

  it should "trigger a file-change session save after a successful save-as" in {
    val newPath  = TestTemp.file("save-as", ".txt")
    val bufferId = BufferId(1)
    val buffer   = Buffer.fromString(bufferId, "x")
    val h        = harness(stateWithBuffer(buffer))

    h.persistence.saveBufferAs(bufferId, newPath).unsafeRunSync()

    h.sessionTriggers.get.unsafeRunSync() shouldBe List(SessionSaveTrigger.FileChange)
  }

  it should "no-op for a buffer id that isn't tracked" in {
    val newPath = TestTemp.file("save-as", ".txt")
    val before  = AppState.initial
    val h       = harness(before)

    h.persistence.saveBufferAs(BufferId(999), newPath).unsafeRunSync()

    h.currentState shouldBe before
  }

  "saveBufferAs in Code mode" should "enqueue an LSP file-opened effect for the new path when the buffer has a recognised language" in {
    val newPath  = TestTemp.file("save-as", ".rs")
    val bufferId = BufferId(1)
    val buffer = Buffer
      .fromString(bufferId, "fn main() {}")
      .copy(document = Buffer.fromString(bufferId, "fn main() {}").document.copy(language = Some(LanguageId.Rust)))
    val state = stateWithBuffer(buffer).copy(persisted =
      stateWithBuffer(buffer).persisted.copy(config = AppConfig.default.withAppMode(AppMode.Code))
    )
    val h = harness(state)

    h.persistence.saveBufferAs(bufferId, newPath).unsafeRunSync()

    h.nextLspEffect() match
      case LspEffect.FileOpened(uri, LanguageId.Rust, _) => uri should include(newPath.getFileName.toString)
      case other                                         => fail(s"expected a FileOpened effect, got $other")
  }

  it should "enqueue nothing when the app is not in Code mode" in {
    val newPath  = TestTemp.file("save-as", ".rs")
    val bufferId = BufferId(1)
    val buffer = Buffer
      .fromString(bufferId, "fn main() {}")
      .copy(document = Buffer.fromString(bufferId, "fn main() {}").document.copy(language = Some(LanguageId.Rust)))
    val state = stateWithBuffer(buffer).copy(persisted =
      stateWithBuffer(buffer).persisted.copy(config = AppConfig.default.withAppMode(AppMode.Prose))
    )
    val h = harness(state)

    h.persistence.saveBufferAs(bufferId, newPath).unsafeRunSync()

    h.queuedLspEffects() shouldBe Nil
  }
