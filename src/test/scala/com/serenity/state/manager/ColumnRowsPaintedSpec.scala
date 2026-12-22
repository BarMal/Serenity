package com.serenity.state.manager

import com.serenity.state.models.CursorPosition
import com.serenity.ui.layout.LayoutEngine
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Regression coverage for #1917 (b), fixed by #2297: columns are filled by pixel height, so no row of a column that
  * holds headings is pushed past the column's bottom and painted nowhere.
  */
class ColumnRowsPaintedSpec extends AnyFlatSpec with Matchers:

  "Every row of a document of headings and drop caps" should "be painted in some column of its page" in {
    val unpainted = for
      scale   <- List(1, 2)
      columns <- List(1, 2, 3)
      fixture = ColumnPagingFixture(scale, columns)
      (line, startColumn) <- fixture.truth
      placed = fixture.placed(fixture.buffer, (line, startColumn))
      state  = fixture.state.copy(persisted = fixture.state.persisted.copy(buffers = Map(placed.id -> placed)))
      panes = LayoutEngine.laidOutPanes(
        state,
        LayoutEngine.calculateLayoutWithUI(state, ColumnPagingFixture.viewportSize)
      )
      if panes.screenPosition(ColumnPagingFixture.paneId, CursorPosition(line, startColumn)).isEmpty
    yield s"${scale}x/$columns columns: row ($line, $startColumn) is on its page but not painted"
    unpainted.take(5) shouldBe empty
  }
