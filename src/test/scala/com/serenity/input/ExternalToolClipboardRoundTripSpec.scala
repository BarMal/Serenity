package com.serenity.input

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.process.{ProcessLauncher, ProcessService}
import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The real X11 tools under the test run's virtual display. CI installs both; elsewhere a missing one is cancelled. */
class ExternalToolClipboardRoundTripSpec extends AnyFlatSpec with Matchers:

  private val text = "héllo wörld ✓ 日本"

  private def roundTrip(tool: ExternalClipboardTool): (Either[ClipboardFailure, Unit], Either[ClipboardFailure, Option[String]], FiniteDuration) =
    assume(sys.env.get("DISPLAY").exists(_.nonEmpty), "needs an X11 display")
    assume(tool.writeCommand.headOption.exists(ExternalClipboardTool.isExecutableOnPath), s"$tool is not installed")
    (for
      logger    <- RecordingLogger.create
      service   <- ProcessService.create(ProcessLauncher.system)(using logger)
      clipboard  = ExternalToolClipboard(tool, service)
      timed     <- clipboard.writeText(text).timed
      read      <- clipboard.readText
    yield (timed._2, read, timed._1)).unsafeRunSync()

  "xclip" should "carry Unicode text to the clipboard and back, without waiting on the child it leaves serving it" in {
    val (written, read, took) = roundTrip(ExternalClipboardTool.Xclip)
    written shouldBe Right(())
    read shouldBe Right(Some(text))
    took should be < 3.seconds
  }

  "xsel" should "carry Unicode text to the clipboard and back" in {
    val (written, read, _) = roundTrip(ExternalClipboardTool.Xsel)
    written shouldBe Right(())
    read shouldBe Right(Some(text))
  }
