package com.serenity.ui.renderer

import com.serenity.state.models.{TextCaretStop, TextVisualLine}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A run is drawn from its first glyph's x at the glyphs' own shaped positions, where a tab has its fixed advance; a
  * measured row puts the text after a tab at the tab's stop instead, so every tab ends a run and the next one starts at
  * the stop's x.
  */
class MeasuredTabRunsSpec extends AnyFlatSpec with Matchers:

  "a measured line" should "start a run after every tab, at the x the tab's stop gives it" in {
    val text  = "ab\tcd\te"
    val xs    = Vector(0.0f, 7.0f, 14.0f, 35.0f, 42.0f, 49.0f, 70.0f, 77.0f)
    val stops = xs.indices.map(index => TextCaretStop(index, xs(index))).toVector
    val line  = TextVisualLine(0, 0, text.length, text, xs.last, stops)
    val runs  = MeasuredLineRuns.of(line, Nil, CharacterRenderer.computeGraphemeSpans(text), Theme.light)
    runs.map(run => (run.text, run.minXPx)) shouldBe Vector(("ab\t", 0.0f), ("cd\t", 35.0f), ("e", 70.0f))
  }
