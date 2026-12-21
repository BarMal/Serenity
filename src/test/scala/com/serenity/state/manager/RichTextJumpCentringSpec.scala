package com.serenity.state.manager

import com.serenity.state.models.CursorPosition
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Regression coverage for #1917 (c), fixed by #2596: a caret that jumps below headings is centred where it is painted,
  * not by a count of rows, with typewriter scrolling off too. The carets are at least a pane from the document's end,
  * where the last screen and not centring decides the view.
  */
class RichTextJumpCentringSpec extends AnyFlatSpec with Matchers:

  import RichScrollFixture.*

  "A caret jumped to below headings" should "be painted as near the pane's middle as any top would paint it" in {
    val misses = for
      columns <- List(40, 60, 80)
      line    <- List(30, 33, 41, 44)
      cursor            = CursorPosition(line, lines(line).length / 2)
      placedState       = placed(state(cursor, columns))
      (painted, middle) = paintedRow(placedState, cursor)
      nearest = tops(placedState, math.max(0, line - 20), line)
        .flatMap((top, row) => paintedRow(withTop(placedState, top, row), cursor)._1)
        .map(row => math.abs(row - middle))
        .minOption
      if painted.map(row => math.abs(row - middle)) != nearest
    yield s"columns=$columns line=$line: painted on $painted, middle $middle, nearest any top paints $nearest"
    misses shouldBe empty
  }
