package com.serenity.input

import java.io.IOException

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ExternalToolClipboardFailureSpec extends AnyFlatSpec with Matchers:

  private def runner(result: IO[ExternalToolClipboard.ProcessOutput]): ExternalToolClipboard.ProcessRunner =
    (_, _, _) => result

  "ExternalToolClipboard" should "report a tool that exits with an error status, naming it" in {
    val clipboard =
      ExternalToolClipboard(ExternalClipboardTool.Xclip, runner(IO.pure(ExternalToolClipboard.ProcessOutput(1, ""))))

    clipboard.writeText("text").unsafeRunSync() shouldBe
      Left(ClipboardFailure.ToolFailed("xclip", "exited with status 1"))
    clipboard.readText.unsafeRunSync() shouldBe Left(ClipboardFailure.ToolFailed("xclip", "exited with status 1"))
  }

  it should "report a tool that could not be started" in {
    val clipboard = ExternalToolClipboard(
      ExternalClipboardTool.WlClipboard,
      runner(IO.raiseError(new IOException("Cannot run program \"wl-copy\": error=2")))
    )

    clipboard.writeText("text").unsafeRunSync() shouldBe
      Left(ClipboardFailure.ToolFailed("wl-copy", "Cannot run program \"wl-copy\": error=2"))
  }

  it should "succeed when the tool exits cleanly" in {
    val clipboard = ExternalToolClipboard(
      ExternalClipboardTool.Xsel,
      runner(IO.pure(ExternalToolClipboard.ProcessOutput(0, "pasted")))
    )

    clipboard.writeText("text").unsafeRunSync() shouldBe Right(())
    clipboard.readText.unsafeRunSync() shouldBe Right(Some("pasted"))
  }
