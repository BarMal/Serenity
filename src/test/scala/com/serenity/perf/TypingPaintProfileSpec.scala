package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.config.SpellCheckConfig
import com.serenity.diagnostics.FrameCounter
import com.serenity.rope.Balance
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The profile's chrome variants must each remove something a typing frame paints, or the bisect they feed measures
  * nothing.
  */
class TypingPaintProfileSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val Frames = 6

  private def typingDraws(variant: TypingPaintProfile.Variant): (Double, Long) =
    val (counts, rowsDrawn) = typingCounts(variant)
    (counts.total.toDouble / Frames, rowsDrawn)

  /** The calls `Frames` typing frames of `variant` made, and the rows they drew. */
  private def typingCounts(variant: TypingPaintProfile.Variant): (DrawCounts, Long) =
    val counts = new DrawCounts
    val cycle =
      TypingPaintProfile.typingCycle(
        CountingFactory(SkiaRasterSurfaceFactory, counts),
        900,
        600,
        1.0,
        variant.config,
        variant.english,
        variant.onMark
      )
    counts.reset()
    val rowsDrawn = (0 until Frames).map { _ =>
      val _ = cycle.next()
      cycle.lastFrame(FrameCounter.RowsDrawn)
    }.sum
    (counts, rowsDrawn)

  private def variant(label: String): TypingPaintProfile.Variant =
    TypingPaintProfile.variants.find(_.label == label).getOrElse(fail(s"no $label variant"))

  private def unchecked(variant: TypingPaintProfile.Variant): TypingPaintProfile.Variant =
    variant.copy(config = variant.config.withSpellCheck(SpellCheckConfig(enabled = false)))

  private def draws(label: String): Double = typingDraws(variant(label))._1

  "The profile's variants" should "start from the full chrome and have distinct labels" in {
    TypingPaintProfile.variants.head.label shouldBe "full"
    TypingPaintProfile.variants.map(_.label).distinct should have size TypingPaintProfile.variants.size.toLong
  }

  it should "each draw rows on a typing frame" in
    TypingPaintProfile.variants.foreach { variant =>
      withClue(s"${variant.label}: ")(typingDraws(variant)._2 should be > 0L)
    }

  // Without the squiggles, which are not chrome: how many a frame draws follows from where the machine's font wraps the
  // rows, and on Windows it outweighed the chrome.
  it should "paint fewer things per typing frame with no chrome than with all of it" in {
    val full    = draws("no_spellcheck")
    val minimal = typingDraws(unchecked(variant("minimal")))._1
    minimal should be > 0.0
    minimal should be < full
  }

  it should "show that the spell-check squiggles are a typing frame's largest single kind of draw call" in {
    val squiggles = draws("full") - draws("no_spellcheck")
    val rest      = typingCounts(variant("no_spellcheck"))._1.snapshot.values.map(_.toDouble / Frames)
    squiggles should be > rest.max
  }

  // A key draws the rows it changed, not its paragraph: about 60 calls a frame in lorem ipsum and 33 in English prose,
  // where drawing the whole paragraph made 118 and 70.
  it should "keep a typing frame to the calls of the rows the key changed" in {
    draws("full") should be <= 64.0
    draws("english") should be <= 36.0
  }

  // A typed row with no mark on it draws no squiggle: spell check adds nothing to its frame but the gutter's mark, which
  // is repainted only when it changes. Typing on a row that holds a misspelt word must still draw that word's mark, so
  // that frame draws more than the same keystroke with spell check off.
  it should "draw far fewer squiggles in English prose than in lorem ipsum, and still the typed row's" in {
    draws("english") should be >= draws("english_no_spellcheck")
    draws("english_on_mark") should be > draws("english_on_mark_no_spellcheck")
    draws("english") should be < draws("full")
    draws("english") - draws("english_no_spellcheck") should be < (draws("full") - draws("no_spellcheck")) / 4
  }

  for (name, factory) <- List("Skia raster" -> SkiaRasterSurfaceFactory) do
    it should s"draw rows in every typing frame it measures on $name" in {
      val cycle = TypingPaintProfile.typingCycle(factory, 900, 600, 1.0, TypingPaintProfile.variants.head.config)
      val drawn = (0 until 12).map { _ =>
        val _ = cycle.next()
        cycle.lastFrame(FrameCounter.RowsDrawn)
      }
      drawn.filter(_ == 0L) shouldBe empty
    }
