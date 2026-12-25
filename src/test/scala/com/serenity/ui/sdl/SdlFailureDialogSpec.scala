package com.serenity.ui.sdl

import java.nio.file.{Path, Paths}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.app.StartupFailure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlFailureDialogSpec extends AnyFlatSpec with Matchers:

  private val logs   = Paths.get("/logs")
  private val notice = StartupFailure.Notice("Serenity could not start", "it failed", "report", logs, None)

  final private case class Asked(text: String, buttons: List[String], default: Int)

  /** Answers each ask with the next of `answers`; what was asked, and the folders `open` was given. */
  private def run(
    answers: List[Either[SdlError, Option[Int]]],
    open: Path => IO[Unit] = _ => IO.unit
  ): (List[Asked], List[Path]) =
    (for
      left   <- Ref.of[IO, List[Either[SdlError, Option[Int]]]](answers)
      asked  <- Ref.of[IO, List[Asked]](Nil)
      opened <- Ref.of[IO, List[Path]](Nil)
      _ <- SdlFailureDialog.askUntilClosed(
        (title, message, buttons, default) =>
          asked.update(_ :+ Asked(s"$title: $message", buttons, default)) >>
            left.modify(remaining => (remaining.drop(1), remaining.headOption.getOrElse(Right(None)))),
        folder => opened.update(_ :+ folder) >> open(folder)
      )(notice)
      questions <- asked.get
      folders   <- opened.get
    yield (questions, folders)).unsafeRunSync()

  "SDL's failure dialog" should "show the notice with Open Logs Folder and Close, Close answering Return and Escape" in {
    val (asked, opened) = run(List(Right(Some(1))))
    asked shouldBe List(Asked("Serenity could not start: it failed", List("Open Logs Folder", "Close"), 1))
    opened shouldBe Nil
  }

  it should "open the logs folder and ask again until it is closed" in {
    val (asked, opened) = run(List(Right(Some(0)), Right(Some(0)), Right(None)))
    asked.size shouldBe 3
    opened shouldBe List(logs, logs)
  }

  it should "end when SDL cannot show a box, leaving the console message" in {
    val (asked, opened) = run(List(Left(SdlError.Call("SDL_ShowMessageBox", "no dialog tool"))))
    asked.size shouldBe 1
    opened shouldBe Nil
  }

  it should "keep asking when the logs folder cannot be opened" in {
    val (asked, opened) =
      run(List(Right(Some(0)), Right(Some(1))), open = _ => IO.raiseError(new RuntimeException("no file manager")))
    asked.size shouldBe 2
    opened shouldBe List(logs)
  }
