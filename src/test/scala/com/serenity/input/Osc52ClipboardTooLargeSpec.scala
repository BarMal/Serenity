package com.serenity.input

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{Logger, LoggerFactory, LoggerName}

class Osc52ClipboardTooLargeSpec extends AnyFlatSpec with Matchers:

  given LoggerFactory[IO] = Slf4jFactory.create[IO]
  given Logger[IO]        = LoggerFactory[IO].getLogger(using LoggerName("Osc52ClipboardTooLargeSpec"))

  "Osc52Clipboard.writeText" should "report a payload too large for the terminal, keeping it in the fallback" in {
    val fallback  = InProcessClipboard[IO].unsafeRunSync()
    val clipboard = Osc52Clipboard[IO](_ => IO.unit, fallback, maxEncodedBytes = 1)

    clipboard.writeText("hello").unsafeRunSync() shouldBe Left(ClipboardFailure.TooLargeForTerminal)
    fallback.readText.unsafeRunSync() shouldBe Right(Some("hello"))
  }
