package com.serenity.state.manager

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.command.*
import com.serenity.keystroke.events.InsertChar
import com.serenity.session.{DiscardReason, DiscardedCopies, DiscardedCopy}
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import com.serenity.text.TextEncoding
import com.serenity.ui.widget.Loadable
import com.serenity.{StateManagerTestSupport, TestTemp}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Every choice that throws text away keeps a copy first, and refuses when it cannot; "Recover Discarded Text" brings a
  * copy back as an untitled buffer.
  */
class DiscardedCopiesStateManagerSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  final private case class Fixture(root: Path, editor: StateManager, file: Path, bufferId: BufferId)

  private val closeFile =
    Command.typed(
      "close",
      "Close the current file.",
      CommandIntent.File(FileIntent.CloseCurrentFile),
      CommandCategory.File
    )

  /** `besideAnother` opens a second file first, so closing the draft leaves a buffer and the start page does not
    * replace the screen.
    */
  private def fixture(
    text: String = "saved",
    discardedIsAFile: Boolean = false,
    besideAnother: Boolean = false
  ): Fixture =
    val root = TestTemp.directory("discarded-copies-state-manager")
    if discardedIsAFile then Files.writeString(root.resolve(DiscardedCopies.DirectoryName), "in the way")
    val file = TestTemp.directory("discarded-copies-docs").resolve("draft.txt")
    Files.writeString(file, text)
    val editor = acquire(
      StateManager(
        testLogger("DiscardedCopiesStateManagerSpec"),
        sessionRootOverride = Some(root),
        dictionaryCache = SharedDictionary.default,
        layoutMeasurerFor = TestMeasure.layoutMeasurerFor
      )
    ).unsafeRunSync()
    if besideAnother then
      val other = file.resolveSibling("other.txt")
      Files.writeString(other, "other")
      editor.fileOpener.openFile(other).unsafeRunSync()
      awaitOpened(editor, other).unsafeRunSync()
    editor.fileOpener.openFile(file).unsafeRunSync()
    val state = awaitOpened(editor, file).unsafeRunSync()
    val bufferId =
      state.persisted.buffers.values.find(_.document.filePath.contains(file)).map(_.id).getOrElse(fail("not opened"))
    Fixture(root, editor, file, bufferId)

  private def run(io: IO[Unit]): Unit = io.timeout(20.seconds).unsafeRunSync()

  private def typed(f: Fixture, text: String): Unit =
    run(text.toList.traverse_(char => f.editor.applyEvent(InsertChar(char))))

  private def textOf(f: Fixture): Option[String] =
    f.editor.getCurrentState.unsafeRunSync().persisted.buffers.get(f.bufferId).map(_.document.content.collect())

  private def kept(f: Fixture): List[(DiscardedCopy, Array[Byte])] =
    val store = DiscardedCopies.create(f.root.resolve(DiscardedCopies.DirectoryName), NoOpLogger.impl[IO])
    store.list.flatMap(_.traverse(copy => store.read(copy).map(copy -> _))).unsafeRunSync()

  private def keptTexts(f: Fixture): List[(DiscardReason, String)] =
    kept(f).map((copy, bytes) => copy.reason -> new String(bytes, StandardCharsets.UTF_8))

  private def notices(f: Fixture): List[String] =
    NoticeReducer.visible(f.editor.getCurrentState.unsafeRunSync()).map(_.message)

  private def closedAnyway(f: Fixture): Unit =
    run(f.editor.executeCommand(closeFile))
    run(f.editor.executeCommand(CloseCommands.resolve(CloseWorkflowChoice.Discard)))

  /** The notices on screen while `command` is still running: `executeCommand` also waits out a notice's own expiry. */
  private def noticesWhileRunning(f: Fixture, command: Command, expected: String): List[String] =
    (for
      running <- f.editor.executeCommand(command).start
      seen    <- awaitState(f.editor)(state => NoticeReducer.visible(state).exists(_.message == expected))
      _       <- running.joinWithNever
    yield NoticeReducer.visible(seen).map(_.message)).timeout(30.seconds).unsafeRunSync()

  private def picker(f: Fixture): Option[ListPicker] =
    val state = f.editor.getCurrentState.unsafeRunSync()
    (state.runtime.modalStack.map(_.modal) ++ state.runtime.uiSurfaces.map(_.content).collect {
      case SurfaceContent.ModalWorkflow(modal) => modal
    }).collectFirst { case Modal.ListPicker(found) if found.title == DiscardedTextRecovery.PickerTitle => found }

  private def choices(f: Fixture): List[ListChoice] =
    picker(f).flatMap(_.items.toOption).fold(Nil)(_.items.toList)

  behavior of "Close Anyway"

  it should "keep the unsaved text before the buffer closes, and say so once" in {
    val f = fixture(besideAnother = true)
    typed(f, "Edited ")
    run(f.editor.executeCommand(closeFile))

    val shown = noticesWhileRunning(f, CloseCommands.resolve(CloseWorkflowChoice.Discard), "Kept a copy of draft.txt")

    awaitState(f.editor)(!_.persisted.buffers.contains(f.bufferId)).unsafeRunSync()
    keptTexts(f) shouldBe List(DiscardReason.ClosedWithoutSaving -> "Edited saved")
    shown.filter(_ == "Kept a copy of draft.txt") should have size 1
  }

  it should "keep the unsaved text when it closes the last buffer too" in {
    val f = fixture()
    typed(f, "Edited ")

    closedAnyway(f)

    awaitState(f.editor)(!_.persisted.buffers.contains(f.bufferId)).unsafeRunSync()
    keptTexts(f) shouldBe List(DiscardReason.ClosedWithoutSaving -> "Edited saved")
  }

  it should "keep the buffer open and its text unchanged when no copy can be kept" in {
    val f = fixture(discardedIsAFile = true)
    typed(f, "Edited ")

    closedAnyway(f)

    awaitState(f.editor)(state => NoticeReducer.visible(state).exists(_.message.startsWith("Couldn't keep a copy")))
      .unsafeRunSync()
    textOf(f) shouldBe Some("Edited saved")
    notices(f).filter(_.startsWith("Couldn't keep a copy of draft.txt, so nothing was discarded")) should have size 1
  }

  behavior of "Reload from disk"

  it should "keep the edits it replaces" in {
    val f = fixture()
    typed(f, "Edited ")
    Files.writeString(f.file, "changed elsewhere")

    run(f.editor.executeCommand(ExternalChangeCommands.reloadFromDisk(f.bufferId)))

    awaitState(f.editor)(
      _.persisted.buffers.get(f.bufferId).exists(_.document.content.collect() == "changed elsewhere")
    )
      .unsafeRunSync()
    keptTexts(f) shouldBe List(DiscardReason.ReloadedFromDisk -> "Edited saved")
  }

  it should "keep nothing when the buffer had no unsaved edits" in {
    val f = fixture()
    Files.writeString(f.file, "changed elsewhere")

    run(f.editor.executeCommand(ExternalChangeCommands.reloadFromDisk(f.bufferId)))

    awaitState(f.editor)(
      _.persisted.buffers.get(f.bufferId).exists(_.document.content.collect() == "changed elsewhere")
    )
      .unsafeRunSync()
    kept(f) shouldBe empty
    notices(f).filter(_.startsWith("Kept a copy")) shouldBe empty
  }

  it should "leave the edits in place when no copy can be kept" in {
    val f = fixture(discardedIsAFile = true)
    typed(f, "Edited ")
    Files.writeString(f.file, "changed elsewhere")

    run(f.editor.executeCommand(ExternalChangeCommands.reloadFromDisk(f.bufferId)))

    awaitState(f.editor)(state => NoticeReducer.visible(state).exists(_.message.startsWith("Couldn't keep a copy")))
      .unsafeRunSync()
    textOf(f) shouldBe Some("Edited saved")
  }

  behavior of "Overwrite"

  it should "keep the version on disk, byte for byte, before writing over it" in {
    val f      = fixture()
    val theirs = "théirs\r\nline two".getBytes(StandardCharsets.ISO_8859_1)
    typed(f, "Edited ")
    Files.write(f.file, theirs)

    run(f.editor.executeCommand(ExternalChangeCommands.overwriteOnDisk(f.bufferId)))

    Files.readString(f.file) shouldBe "Edited saved"
    kept(f).map((copy, bytes) => (copy.reason, copy.fileBytesExtension, bytes.toSeq)) shouldBe List(
      (DiscardReason.OverwrittenOnDisk, Some("txt"), theirs.toSeq)
    )
  }

  it should "not write over the file when its version cannot be kept" in {
    val f = fixture(discardedIsAFile = true)
    typed(f, "Edited ")
    Files.writeString(f.file, "theirs")

    f.editor
      .executeCommand(ExternalChangeCommands.overwriteOnDisk(f.bufferId))
      .attempt
      .timeout(20.seconds)
      .unsafeRunSync()

    Files.readString(f.file) shouldBe "theirs"
    textOf(f) shouldBe Some("Edited saved")
  }

  behavior of "Reopen as another encoding"

  it should "keep the edits it throws away" in {
    val f = fixture()
    typed(f, "Edited ")

    run(
      f.editor.executeCommand(
        ReopenWithEncodingCommands.reopen(f.bufferId, TextEncoding.Windows1252, discardEdits = true)
      )
    )

    awaitState(f.editor)(_.persisted.buffers.get(f.bufferId).exists(_.document.content.collect() == "saved"))
      .unsafeRunSync()
    keptTexts(f) shouldBe List(DiscardReason.ReopenedWithEncoding -> "Edited saved")
  }

  behavior of "Recover Discarded Text"

  it should "list the kept copies and open the chosen one as a new untitled buffer" in {
    val f = fixture()
    typed(f, "Edited ")
    closedAnyway(f)
    awaitState(f.editor)(!_.persisted.buffers.contains(f.bufferId)).unsafeRunSync()

    run(f.editor.executeCommand(DiscardedTextCommands.recover))

    val listed = choices(f)
    listed.map(_.label) shouldBe List("draft.txt")
    listed.flatMap(_.detail).map(_.startsWith("Closed without saving · Today ")) shouldBe List(true)

    run(f.editor.executeCommand(listed.headOption.getOrElse(fail("no choice")).action))

    val reopened = awaitState(f.editor)(state =>
      state.focusedBufferId.flatMap(state.persisted.buffers.get).exists(_.document.content.collect() == "Edited saved")
    ).unsafeRunSync()
    val buffer = reopened.focusedBufferId.flatMap(reopened.persisted.buffers.get).getOrElse(fail("no buffer"))
    buffer.document.filePath shouldBe None
    buffer.hasUnsavedChanges shouldBe true
    Files.readString(f.file) shouldBe "saved"
  }

  it should "say in one line that nothing was kept, when nothing was" in {
    val f = fixture()

    run(f.editor.executeCommand(DiscardedTextCommands.recover))

    picker(f).map(_.items) shouldBe Some(Loadable.Empty(DiscardedTextRecovery.NothingKept))
  }

end DiscardedCopiesStateManagerSpec
