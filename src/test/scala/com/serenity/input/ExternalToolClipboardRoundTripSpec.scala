package com.serenity.input

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.process.{ProcessLauncher, ProcessService}
import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The real X11 tools under the test run's virtual display. CI installs both; elsewhere a missing one is cancelled. */
class ExternalToolClipboardRoundTripSpec extends AnyFlatSpec with Matchers:

  private val text = "héllo wörld ✓ 日本"

  private def writers(tool: ExternalClipboardTool): Set[Long] =
    ProcessHandle
      .allProcesses()
      .iterator()
      .asScala
      .filter { process =>
        val info = process.info()
        info.command().toScala.exists(_.endsWith("/" + tool.writeCommand.head)) &&
        info.arguments().toScala.exists(_.toList == tool.writeCommand.tail)
      }
      .map(_.pid)
      .toSet

  /** The write's result, the read's result, and the writers that were alive when the write returned but not before it
    * began: a tool that leaves a child serving the clipboard leaves that child there.
    */
  private def roundTrip(
    tool: ExternalClipboardTool
  ): (Either[ClipboardFailure, Unit], Either[ClipboardFailure, Option[String]], Set[Long]) =
    assume(sys.env.get("DISPLAY").exists(_.nonEmpty), "needs an X11 display")
    assume(tool.writeCommand.headOption.exists(ExternalClipboardTool.isExecutableOnPath), s"$tool is not installed")
    (for
      logger  <- RecordingLogger.create
      service <- ProcessService.create(ProcessLauncher.system)(using logger)
      clipboard = ExternalToolClipboard(tool, service)
      before  <- IO.blocking(writers(tool))
      written <- clipboard.writeText(text)
      after   <- IO.blocking(writers(tool))
      read    <- clipboard.readText
    yield (written, read, after -- before)).unsafeRunSync()

  // xclip's child serves the clipboard until another client takes it, so a write that waited on the child would return
  // only once the child had gone. A wall-clock bound stood in for this until it failed a correct write that a loaded
  // shard's X server slowed to 3.5 s (job 159886313129).
  "xclip" should "carry Unicode text to the clipboard and back, returning while the child it leaves still serves it" in {
    val (written, read, leftServing) = roundTrip(ExternalClipboardTool.Xclip)
    written shouldBe Right(())
    leftServing should not be empty
    read shouldBe Right(Some(text))
  }

  "xsel" should "carry Unicode text to the clipboard and back" in {
    val (written, read, _) = roundTrip(ExternalClipboardTool.Xsel)
    written shouldBe Right(())
    read shouldBe Right(Some(text))
  }
