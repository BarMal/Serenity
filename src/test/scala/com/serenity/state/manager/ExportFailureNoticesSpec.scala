package com.serenity.state.manager

import java.io.IOException
import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.command.CommandRegistry
import com.serenity.io.FileDialog
import com.serenity.keystroke.events.InsertChar
import com.serenity.rope.Balance
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary}
import org.scalatest.Assertion
import org.scalatest.concurrent.Eventually.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop.TableDrivenPropertyChecks
import org.scalatest.time.{Seconds, Span}
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory

/** An export that writes no file says so on screen, not only in the log. */
class ExportFailureNoticesSpec
    extends AnyFlatSpec
    with Matchers
    with TableDrivenPropertyChecks
    with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val exports = Table(
    ("command", "file name"),
    ("export-manuscript-docx", "novel.docx"),
    ("export-manuscript-epub", "novel.epub"),
    ("export-manuscript-pdf", "novel.pdf"),
    ("export-theme", "quiet.conf")
  )

  private def dialogAnswering(answer: IO[Option[Path]]): FileDialog =
    FileDialog(
      "a test dialog",
      chooseOpenFile = _ => IO.pure(None),
      chooseSaveFile = (_, _) => answer,
      chooseFolder = _ => IO.pure(None)
    )

  /** The command runs in the background: running it to its end waits for the notice's own expiry as well. */
  private def noticesAfter(command: String, dialog: Option[FileDialog], text: String = "x")(
    expected: List[String]
  ): Assertion =
    val manager = acquire(
      StateManager
        .apply(
          LoggerFactory[IO].getLoggerFromName("ExportFailureNoticesSpec"),
          fileDialog = dialog,
          dictionaryCache = SharedDictionary.default
        )
    )
      .unsafeRunSync()
    text.foreach(char => manager.applyEvent(InsertChar(char)).unsafeRunSync())
    manager
      .executeCommand(CommandRegistry.default.findCommand(command).getOrElse(fail(s"no $command")))
      .start
      .unsafeRunSync()
    eventually(timeout(Span(10, Seconds))) {
      NoticeReducer.visible(manager.getCurrentState.unsafeRunSync()).map(_.message) shouldBe expected
    }

  "An export" should "say it isn't available where there is no save dialog" in
    forAll(exports)((command, _) => noticesAfter(command, None)(List("Export isn't available in the terminal.")))

  it should "name the file and the cause when it cannot be written" in
    forAll(exports) { (command, fileName) =>
      val notAFolder = Files.writeString(TestTemp.directory("export-failure").resolve("notes"), "a file")
      val target     = notAFolder.resolve(fileName)
      noticesAfter(command, Some(dialogAnswering(IO.pure(Some(target)))))(
        List(s"Couldn't export $fileName: a file is in the way of its folder.")
      )
    }

  it should "say the save dialog could not be shown when that is what failed" in
    forAll(exports) { (command, _) =>
      noticesAfter(command, Some(dialogAnswering(IO.raiseError(IOException("no portal")))))(
        List("Couldn't show the file dialog: no portal.")
      )
    }

  "A manuscript export" should "say so when there is no text to export" in
    noticesAfter("export-manuscript-docx", Some(dialogAnswering(IO.pure(Some(Path.of("novel.docx"))))), text = "")(
      List("Couldn't export novel.docx: there is no text to export.")
    )
