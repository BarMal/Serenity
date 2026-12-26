package com.serenity.ui.sdl

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.input.ClipboardFailure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlClipboardSpec extends AnyFlatSpec with Matchers:

  private val refused = SdlError.Call("SDL_SetClipboardText", "no clipboard on this display")

  "The SDL clipboard" should "pass through what SDL reads and writes" in {
    val clipboard = SdlClipboard.of(IO.pure(Right(Some("copied"))), _ => IO.pure(Right(())))
    clipboard.readText.unsafeRunSync() shouldBe Right(Some("copied"))
    clipboard.writeText("copied").unsafeRunSync() shouldBe Right(())
  }

  it should "say the system clipboard is unavailable, with SDL's reason, when SDL refuses" in {
    val clipboard = SdlClipboard.of(IO.pure(Left(refused)), _ => IO.pure(Left(refused)))
    val failure   = ClipboardFailure.SystemUnavailable(refused.describe)
    clipboard.readText.unsafeRunSync() shouldBe Left(failure)
    clipboard.writeText("lost").unsafeRunSync() shouldBe Left(failure)
  }

  it should "say the same of an error the call throws, rather than failing the input batch" in {
    val clipboard =
      SdlClipboard.of(IO.raiseError(new IllegalStateException("window closed")), _ => IO.unit.map(Right(_)))
    clipboard.readText.unsafeRunSync() shouldBe Left(ClipboardFailure.SystemUnavailable("window closed"))
  }

  "SDL's primary selection" should "be the desktop's on X11 and Wayland" in {
    SdlClipboard.hasPrimarySelection(Some("x11")) shouldBe true
    SdlClipboard.hasPrimarySelection(Some("wayland")) shouldBe true
  }

  it should "be absent elsewhere, where SDL only keeps a copy Serenity alone can read" in
    List(Some("windows"), Some("cocoa"), Some("offscreen"), Some("dummy"), None).foreach { driver =>
      SdlClipboard.hasPrimarySelection(driver) shouldBe false
    }
