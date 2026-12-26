package com.serenity.input

import scala.concurrent.duration.*

import cats.effect.testkit.TestControl
import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Another app can hold the Win32 clipboard for a moment, so opening it is retried before giving up. */
class WindowsClipboardOpenSpec extends AnyFlatSpec with Matchers:

  private def opening(refusals: Int): IO[(Either[ClipboardFailure, String], Int)] =
    for
      tries  <- Ref.of[IO, Int](0)
      result <- WindowsClipboard.whenOpen(tries.updateAndGet(_ + 1).map(n => Option.when(n > refusals)("done")))
      count  <- tries.get
    yield (result, count)

  "WindowsClipboard.whenOpen" should "retry while another app holds the clipboard" in {
    TestControl.executeEmbed(opening(refusals = 3)).unsafeRunSync() shouldBe (Right("done"), 4)
  }

  it should "say the clipboard is in use when it never comes free" in {
    val (result, tries) = TestControl.executeEmbed(opening(refusals = Int.MaxValue)).unsafeRunSync()
    result shouldBe Left(ClipboardFailure.SystemUnavailable("another app is using it"))
    tries shouldBe WindowsClipboard.OpenAttempts
  }

  it should "give up within half a second" in {
    val waited = TestControl.executeEmbed(opening(refusals = Int.MaxValue).timed.map(_._1)).unsafeRunSync()
    waited should be <= 500.millis
  }
