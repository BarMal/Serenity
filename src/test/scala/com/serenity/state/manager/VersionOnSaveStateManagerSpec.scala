package com.serenity.state.manager

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.command.{Command, CommandCategory, CommandIntent, FileIntent}
import com.serenity.keystroke.events.InsertChar
import com.serenity.session.RevisionHistory
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import com.serenity.{StateManagerTestSupport, TestTemp}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Each save that changes a file keeps a version of it (#1208), and keeping one can never cost the save. */
class VersionOnSaveStateManagerSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val save =
    Command.typed(
      "save",
      "Save the current file.",
      CommandIntent.File(FileIntent.SaveCurrentFile),
      CommandCategory.File
    )

  final private case class Fixture(root: Path, editor: StateManager, file: Path)

  private def fixture(historyIsAFile: Boolean = false): Fixture =
    val root = TestTemp.directory("version-on-save")
    if historyIsAFile then Files.writeString(root.resolve(RevisionHistory.DirectoryName), "in the way")
    val file = TestTemp.directory("version-on-save-docs").resolve("chapter.txt")
    Files.writeString(file, "Opening line.")
    val editor = acquire(
      StateManager(
        testLogger("VersionOnSaveStateManagerSpec"),
        sessionRootOverride = Some(root),
        dictionaryCache = SharedDictionary.default,
        layoutMeasurerFor = TestMeasure.layoutMeasurerFor
      )
    ).unsafeRunSync()
    editor.fileOpener.openFile(file).unsafeRunSync()
    awaitOpened(editor, file).unsafeRunSync()
    Fixture(root, editor, file)

  private def typedAndSaved(f: Fixture, text: String): Unit =
    (text.toList.traverse_(char => f.editor.applyEvent(InsertChar(char))) >> f.editor.executeCommand(save))
      .timeout(20.seconds)
      .unsafeRunSync()

  // Versions are written after the save returns; listing through the keeper waits until those queued before it are.
  private def versions(f: Fixture): List[String] =
    val keeper = f.editor.composition.versionKeeper
    keeper
      .versions(f.file, _ => IO.none)
      .flatMap(_.traverse(keeper.read(f.file, _)))
      .map(_.map(new String(_, StandardCharsets.UTF_8)))
      .unsafeRunSync()

  "Saving a changed file" should "keep a version of what was written, newest first" in {
    val f = fixture()

    typedAndSaved(f, "A. ")
    typedAndSaved(f, "B. ")

    versions(f) shouldBe List(Files.readString(f.file), "A. Opening line.")
  }

  "Saving a file that has not changed" should "keep no new version" in {
    val f = fixture()
    typedAndSaved(f, "A. ")

    f.editor.executeCommand(save).timeout(20.seconds).unsafeRunSync()

    versions(f) should have size 1
  }

  "A history that cannot keep a version" should "leave the save done" in {
    val f = fixture(historyIsAFile = true)

    typedAndSaved(f, "A. ")

    Files.readString(f.file) shouldBe "A. Opening line."
    f.editor.getCurrentState.unsafeRunSync().persisted.buffers.values.exists(_.hasUnsavedChanges) shouldBe false
  }
