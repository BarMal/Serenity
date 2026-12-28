package com.serenity.ui.layout

import java.nio.charset.StandardCharsets

import scala.util.Random

import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.WrapFixtures.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The text of #3123 at the width it failed at: the exact search, which a row falls back to when its advances cannot
  * decide the fit, ends every row where the advances do. It measured each tab of a candidate window holding a quotation
  * mark wider than the row draws it, and broke rows at 3058, 6156 and 9591 a word early.
  */
class ExactSearchTabRowsSpec extends AnyFlatSpec with Matchers:

  private val text =
    new String(getClass.getResourceAsStream("/wrap/issue-3123-serif.txt").readAllBytes(), StandardCharsets.UTF_8)

  private def named(name: String): Layout =
    layouts.find(_.name == name).getOrElse(fail(s"WrapFixtures has no $name layout"))

  /** The width #3123 was found at, and one at which the bundled font breaks the text into as many rows. */
  private val Width        = 1311
  private val BundledWidth = 1200

  // The machine's own serif is what #3123 was found in; a font that ships with the app fills as many rows everywhere.
  "the exact search" should "end every row of the #3123 text where the advances do" in {
    rowsAgreeing(named("serif"), Width) should be > 1
    rowsAgreeing(named("noto-sans-kerned"), BundledWidth) should be > 60
  }

  private def rowsAgreeing(layout: Layout, width: Int): Int =
    val memos     = TestMeasure.layoutMemos()
    val spec      = keyFor(text, layout, width)
    val measuring = memos.measuring(spec.measuredLayout)
    val byAdvance = ParagraphMeasurement(spec, 0, Int.MaxValue, measuring, memos.boundaries)
    val byExact   = ParagraphMeasurement.assembled(spec, None, measuring, memos.boundaries)
    val starts    = wrap(text, TestMeasure.wrapCache(), layout, width).map(_.startColumn)

    val disagreements = starts.flatMap { start =>
      val advance = TextLayoutSnapshot.wrapRow(spec, byAdvance, start, 0, memos).endColumn
      val exact   = TextLayoutSnapshot.wrapRow(spec, byExact, start, 0, memos).endColumn
      Option.when(advance != exact)((start, advance, exact))
    }
    withClue(s"${layout.name}: ")(disagreements shouldBe Nil)
    starts.size

  // A character past the break used to choose the shaper for the whole window the exact search measures, which the
  // row it ends never draws with. The tab was one way that showed; this looks for any other.
  it should "end a row where the advances do, whatever non-Latin character sits just past its break" in {
    val random       = new Random(20261226L)
    val words        = Vector("the", "AV", "To", "office", "waffle", "fi", "Wave", "quiet", "jy", "Ta", "a\tb", "x")
    val pastEnd      = Vector("\u2018", "\u2019", "\u201c", "\u2014", "\u03b1", "e\u0301", "\u7684", "\u05d0", "\u00e9")
    val proseLayouts = layouts.filterNot(_.forceCellLayout)
    val memos        = TestMeasure.layoutMemos()

    val disagreements = (0 until 300).flatMap { n =>
      val layout     = proseLayouts(n % proseLayouts.length)
      val width      = 180 + random.nextInt(700)
      val plain      = Iterator.continually(words(random.nextInt(words.length))).take(80).mkString(" ")
      val end        = rowEnd(plain, layout, width, memos, exact = false)
      val at         = (end + random.nextInt(3)).min(plain.length)
      val text       = plain.substring(0, at) + pastEnd(random.nextInt(pastEnd.length)) + plain.substring(at)
      val byAdvances = rowEnd(text, layout, width, memos, exact = false)
      val byExact    = rowEnd(text, layout, width, memos, exact = true)
      Option.when(byAdvances != byExact)((layout.name, width, text.take(byAdvances + 4), byAdvances, byExact))
    }
    disagreements shouldBe Nil
  }

  private def rowEnd(text: String, layout: Layout, width: Int, memos: LayoutMemos, exact: Boolean): Int =
    val spec      = keyFor(text, layout, width)
    val measuring = memos.measuring(spec.measuredLayout)
    val window =
      if exact then ParagraphMeasurement.assembled(spec, None, measuring, memos.boundaries)
      else ParagraphMeasurement(spec, 0, Int.MaxValue, measuring, memos.boundaries)
    TextLayoutSnapshot.wrapRow(spec, window, 0, 0, memos).endColumn
