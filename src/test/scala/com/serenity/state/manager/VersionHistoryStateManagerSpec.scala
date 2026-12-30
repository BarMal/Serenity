package com.serenity.state.manager

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.command.{Command, CommandCategory, CommandIntent, FileIntent, VersionHistoryCommands}
import com.serenity.keystroke.events.{Enter, InsertChar, Undo}
import com.serenity.session.VersionReason
import com.serenity.state.models.*
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import com.serenity.{StateManagerTestSupport, TestTemp}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Version History end to end (#1208): saves keep versions, the picker lists them, and a restore puts one back as an
  * edit that one Undo takes away, having kept the text it replaced.
  */
class VersionHistoryStateManagerSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val save =
    Command.typed(
      "save",
      "Save the current file.",
      CommandIntent.File(FileIntent.SaveCurrentFile),
      CommandCategory.File
    )

  final private case class Fixture(editor: StateManager, file: Path, bufferId: BufferId)

  private def fixture(): Fixture =
    val file = TestTemp.directory("version-history-docs").resolve("chapter.txt")
    Files.writeString(file, "Opening line.")
    val editor = acquire(
      StateManager(
        testLogger("VersionHistoryStateManagerSpec"),
        sessionRootOverride = Some(TestTemp.directory("version-history")),
        dictionaryCache = SharedDictionary.default,
        layoutMeasurerFor = TestMeasure.layoutMeasurerFor
      )
    ).unsafeRunSync()
    editor.fileOpener.openFile(file).unsafeRunSync()
    val state = awaitOpened(editor, file).unsafeRunSync()
    val bufferId =
      state.persisted.buffers.values.find(_.document.filePath.contains(file)).map(_.id).getOrElse(fail("not opened"))
    Fixture(editor, file, bufferId)

  private def run(io: IO[Unit]): Unit = io.timeout(20.seconds).unsafeRunSync()

  private def typedAndSaved(f: Fixture, text: String): Unit =
    run(text.toList.traverse_(char => f.editor.applyEvent(InsertChar(char))) >> f.editor.executeCommand(save))

  private def textOf(state: AppState, f: Fixture): String =
    state.persisted.buffers(f.bufferId).document.content.collect()

  private def choices(state: AppState): List[ListChoice] =
    state.runtime.uiSurfaces
      .map(_.content)
      .collectFirst {
        case SurfaceContent.ModalWorkflow(Modal.ListPicker(picker))
            if picker.title == VersionHistoryBrowser.PickerTitle =>
          picker.items.toOption.fold(Nil)(_.items.toList)
      }
      .getOrElse(Nil)

  private def browsed(f: Fixture, count: Int): List[ListChoice] =
    run(f.editor.executeCommand(VersionHistoryCommands.browse))
    choices(awaitState(f.editor)(choices(_).size == count).timeout(20.seconds).unsafeRunSync())

  "Version History" should "list each save, newest first" in {
    val f = fixture()
    typedAndSaved(f, "A. ")
    typedAndSaved(f, "B. ")

    browsed(f, 2).map(_.detail) shouldBe List(Some("Saved · same length"), Some("Saved · \u22121 word"))
  }

  it should "follow a document renamed outside Serenity to where it now is" in {
    val f = fixture()
    typedAndSaved(f, "A. ")
    typedAndSaved(f, "B. ")
    val renamed = f.file.resolveSibling("chapter-one.txt")
    Files.move(f.file, renamed)

    run(f.editor.fileOpener.openFile(renamed))
    awaitOpened(f.editor, renamed).timeout(20.seconds).unsafeRunSync()

    browsed(f, 2).map(_.detail) shouldBe List(Some("Saved · same length"), Some("Saved · \u22121 word"))
  }

  "Restoring a version" should "put it back as one undoable edit, keeping the text it replaced" in {
    val f = fixture()
    typedAndSaved(f, "A. ")
    typedAndSaved(f, "B. ")
    run(f.editor.applyEvent(InsertChar('C')))
    val older = browsed(f, 2).last

    run(f.editor.executeCommand(older.action))
    val restored =
      awaitState(f.editor)(textOf(_, f) == "A. Opening line.").timeout(20.seconds).unsafeRunSync()

    restored.persisted.buffers(f.bufferId).document.isDirty shouldBe true
    Files.readString(f.file) shouldBe "A. B. Opening line."
    val keeper = f.editor.composition.versionKeeper
    val kept = keeper
      .versions(f.file, _ => IO.none)
      .flatMap(
        _.traverse(v => keeper.read(f.file, v).map(bytes => v.reason -> new String(bytes, StandardCharsets.UTF_8)))
      )
      .unsafeRunSync()
    kept.headOption shouldBe Some(VersionReason.BeforeRestore -> "A. B. COpening line.")

    run(f.editor.applyEvent(Undo))
    textOf(f.editor.getCurrentState.unsafeRunSync(), f) shouldBe "A. B. COpening line."
  }

  "Naming this version" should "keep the text under that name, which the picker then shows" in {
    val f = fixture()
    typedAndSaved(f, "A. ")
    run(f.editor.applyEvent(InsertChar('B')))

    run(f.editor.executeCommand(VersionHistoryCommands.name))
    awaitState(f.editor)(_.runtime.uiSurfaces.exists(_.content match
      case SurfaceContent.ModalWorkflow(Modal.TextPrompt(prompt)) =>
        prompt.purpose == TextPromptPurpose.VersionName(f.bufferId)
      case _ => false)).timeout(20.seconds).unsafeRunSync()
    run("First draft".toList.traverse_(char => f.editor.applyEvent(InsertChar(char))) >> f.editor.applyEvent(Enter))

    val named = browsed(f, 2).head
    named.label shouldBe "First draft"
    named.detail.exists(_.startsWith("Named")) shouldBe true
  }

end VersionHistoryStateManagerSpec
