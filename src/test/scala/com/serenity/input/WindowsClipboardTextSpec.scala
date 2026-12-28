package com.serenity.input

import java.nio.charset.StandardCharsets

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How text is laid out for the Win32 clipboard's `CF_UNICODETEXT`: UTF-16LE, ended by a zero character. */
class WindowsClipboardTextSpec extends AnyFlatSpec with Matchers:

  private val text = "héllo wörld ✓ 😀"

  "WindowsClipboard.encode" should "write UTF-16LE with a zero character after the text" in {
    val bytes = WindowsClipboard.encode(text)
    bytes.take(bytes.length - 2) shouldBe text.getBytes(StandardCharsets.UTF_16LE)
    bytes.takeRight(2) shouldBe Array[Byte](0, 0)
  }

  "WindowsClipboard.decode" should "read back what encode wrote" in {
    WindowsClipboard.decode(WindowsClipboard.encode(text)) shouldBe text
  }

  it should "stop at the first zero character, as the clipboard's own readers do" in {
    WindowsClipboard.decode(WindowsClipboard.encode("first") ++ WindowsClipboard.encode("second")) shouldBe "first"
  }

  it should "take the whole buffer when another app left out the zero character" in {
    WindowsClipboard.decode("no end".getBytes(StandardCharsets.UTF_16LE)) shouldBe "no end"
  }

  it should "ignore a trailing odd byte" in {
    WindowsClipboard.decode("ab".getBytes(StandardCharsets.UTF_16LE) :+ 7.toByte) shouldBe "ab"
  }
