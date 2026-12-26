package com.serenity.ui.layout

import java.nio.charset.StandardCharsets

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

  private val serif = layouts.find(_.name == "serif").getOrElse(fail("WrapFixtures has no serif layout"))
  private val Width = 1311

  "the exact search" should "end every row of the #3123 text where the advances do" in {
    val memos     = TestMeasure.layoutMemos()
    val spec      = keyFor(text, serif, Width)
    val measuring = memos.measuring(spec.measuredLayout)
    val byAdvance = ParagraphMeasurement(spec, 0, Int.MaxValue, measuring, memos.boundaries)
    val byExact   = ParagraphMeasurement.assembled(spec, None, measuring, memos.boundaries)
    val starts    = wrap(text, TestMeasure.wrapCache(), serif, Width).map(_.startColumn)

    starts.size should be > 60
    val disagreements = starts.flatMap { start =>
      val advance = TextLayoutSnapshot.wrapRow(spec, byAdvance, start, 0, memos).endColumn
      val exact   = TextLayoutSnapshot.wrapRow(spec, byExact, start, 0, memos).endColumn
      Option.when(advance != exact)((start, advance, exact))
    }
    disagreements shouldBe Nil
  }
