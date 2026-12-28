package com.serenity.input

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SystemClipboardGuardSpec extends AnyFlatSpec with Matchers:

  "SystemClipboard.guarded" should "turn a system clipboard that throws into a reported failure" in {
    val clipboard = SystemClipboard.guarded[IO](
      read = IO.raiseError(new IllegalStateException("no display")),
      write = _ => IO.raiseError(new IllegalStateException("cannot open system clipboard"))
    )

    clipboard.readText.unsafeRunSync() shouldBe Left(ClipboardFailure.SystemUnavailable("no display"))
    clipboard.writeText("text").unsafeRunSync() shouldBe
      Left(ClipboardFailure.SystemUnavailable("cannot open system clipboard"))
  }

  it should "pass through what a working clipboard returns, failures included" in {
    val refused = ClipboardFailure.SystemUnavailable("another app is using it")
    val clipboard =
      SystemClipboard.guarded[IO](read = IO.pure(Right(Some("text"))), write = _ => IO.pure(Left(refused)))

    clipboard.readText.unsafeRunSync() shouldBe Right(Some("text"))
    clipboard.writeText("text").unsafeRunSync() shouldBe Left(refused)
  }
