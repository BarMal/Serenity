package com.serenity.input

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.keystroke.events.{MouseButton, MouseClick, Paste, PrimaryPaste}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A middle click reads the primary selection before it is applied (#3143), as a paste reads the clipboard. */
class MiddleClickPrimaryReadSpec extends AnyFlatSpec with Matchers:

  private val middle  = MouseClick(6, 4, button = MouseButton.Middle)
  private val primary = MouseClick(6, 4)

  private def primaryHolding(read: Either[ClipboardFailure, Option[String]]): (SystemClipboard[IO], Ref[IO, Int]) =
    val reads = Ref.unsafe[IO, Int](0)
    (SystemClipboard[IO](reads.update(_ + 1).as(read), _ => IO.pure(Right(()))), reads)

  "A middle click" should "be applied in a dispatch of its own, after the primary selection is read" in {
    ClipboardEventSync.touchesSystemClipboard(middle) shouldBe true
  }

  it should "become a paste of the primary selection at the click" in {
    val (selection, _) = primaryHolding(Right(Some("chosen")))
    ClipboardEventSync.withPrimarySelection(middle, Some(selection)).unsafeRunSync() shouldBe
      PrimaryPaste(middle, "chosen")
  }

  it should "paste the primary selection's CRLF and CR line endings as LF" in {
    val (selection, _) = primaryHolding(Right(Some("a\r\nb\rc")))
    ClipboardEventSync.withPrimarySelection(middle, Some(selection)).unsafeRunSync() shouldBe
      PrimaryPaste(middle, "a\nb\nc")
  }

  it should "stay a plain click when the primary selection is empty, unreadable or absent" in {
    List(Right(None), Right(Some("")), Left(ClipboardFailure.NoTool)).foreach { read =>
      val (selection, _) = primaryHolding(read)
      ClipboardEventSync.withPrimarySelection(middle, Some(selection)).unsafeRunSync() shouldBe middle
    }
    ClipboardEventSync.withPrimarySelection(middle, None).unsafeRunSync() shouldBe middle
  }

  "Any other event" should "be left as it is, without reading the primary selection" in {
    val (selection, reads) = primaryHolding(Right(Some("chosen")))
    List(primary, Paste).foreach { event =>
      ClipboardEventSync.withPrimarySelection(event, Some(selection)).unsafeRunSync() shouldBe event
    }
    reads.get.unsafeRunSync() shouldBe 0
    ClipboardEventSync.touchesSystemClipboard(primary) shouldBe false
  }
