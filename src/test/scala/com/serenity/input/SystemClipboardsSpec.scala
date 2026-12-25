package com.serenity.input

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.process.{ProcessLauncher, ProcessService}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

class SystemClipboardsSpec extends AnyFlatSpec with Matchers:

  given Logger[IO] = NoOpLogger.impl[IO]

  private val windowClipboard =
    SystemClipboard.infallible[IO](IO.pure(Some("from the window")), _ => IO.unit)

  private def clipboardFor(strategy: ClipboardStrategy, host: Option[SystemClipboard[IO]]) =
    ProcessService
      .create(ProcessLauncher.system)
      .flatMap(service => SystemClipboards.of(strategy, terminalWriter = None, service, host))
      .unsafeRunSync()

  "SystemClipboards" should "hand the window system's own clipboard out when that is the strategy" in {
    clipboardFor(ClipboardStrategy.Host, Some(windowClipboard)).readText.unsafeRunSync() shouldBe
      Right(Some("from the window"))
  }

  it should "say no clipboard is reachable when the strategy names a window clipboard there is none of" in {
    clipboardFor(ClipboardStrategy.Host, None).readText.unsafeRunSync() shouldBe Left(ClipboardFailure.NoTool)
  }
