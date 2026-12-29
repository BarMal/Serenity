package com.serenity.input

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The real Win32 clipboard; runs on the Windows test job only. */
class WindowsClipboardRoundTripSpec extends AnyFlatSpec with Matchers:

  private val windows = System.getProperty("os.name", "").toLowerCase.contains("windows")

  "The Win32 clipboard" should "carry Unicode text out and back" in {
    assume(windows, "the Win32 clipboard exists on Windows only")
    val clipboard = WindowsClipboard()
    val text      = "héllo wörld ✓ 😀 日本"

    clipboard.writeText(text).unsafeRunSync() shouldBe Right(())
    clipboard.readText.unsafeRunSync() shouldBe Right(Some(text))
  }
