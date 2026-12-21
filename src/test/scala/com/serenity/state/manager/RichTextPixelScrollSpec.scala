package com.serenity.state.manager

import com.serenity.keystroke.events.{PageDown, PageUp, TextEntryEvent}
import com.serenity.state.models.{AppState, CursorPosition}
import com.serenity.state.reducers.EditorEventReducer
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{ScrollbarGeometry, TrackHit}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The scrollbar and the page keys of a document whose rows are not all one line tall (#1917, 6b): they measure the
  * document as it is painted, in pixels, so a page of headings is as long on the bar as it is on screen, and a page
  * move goes one screen's height whatever the rows it passes.
  */
class RichTextPixelScrollSpec extends AnyFlatSpec with Matchers:

  import RichScrollFixture.{*, given}

  private val widths = List(40, 60, 80)

  private def at(state: AppState, line: Int, row: Int): AppState = withTop(state, line, row)

  private def placedAt(columns: Int, cursor: CursorPosition): AppState = placed(state(cursor, columns))

  private def painted(rows: Vector[PaintedRow], line: Int, row: Int): Int =
    rows.indexWhere(_.line == line) + row

  /** The painted row a cursor is on: the last row of its line that starts at or before it. */
  private def paintedAt(rows: Vector[PaintedRow], cursor: CursorPosition): Int =
    rows.lastIndexWhere(row => row.line == cursor.line && row.startColumn <= cursor.column)

  "The scrollbar of a rich document" should "measure the document, the screen and the view's place in painted pixels" in {
    val misses = for
      columns <- widths
      base = placedAt(columns, CursorPosition(20, 0))
      view = at(base, 20, 0)
      rows = wholeDocument(view)
      extent = AuthoritativeUiScene(TestMeasure.wrapCache())
        .forState(view, paneSize(columns))
        .paneScrolls(paneId)
        .extent
      expected = (rows(painted(rows, 20, 0)).topPx, paneHeightPx(view), rows.last.bottomPx)
      if (extent.firstRow, extent.visibleRows, extent.totalRows) != expected
    yield s"columns=$columns: (first, visible, total) = ${(extent.firstRow, extent.visibleRows, extent.totalRows)}, painted $expected"
    misses shouldBe empty
  }

  "A click in the track below the thumb" should "move the view on a screen, less a row of context, skipping no row" in {
    val misses = for
      columns <- widths
      base        = placedAt(columns, CursorPosition(20, 0))
      view        = at(base, 20, 0)
      rows        = wholeDocument(view)
      scroll      = AuthoritativeUiScene(TestMeasure.wrapCache()).forState(view, paneSize(columns)).paneScrolls(paneId)
      (line, row) = scroll.viewportTop(ScrollbarGeometry.firstRowAfterPress(scroll.extent, TrackHit.BelowThumb))
      reach       = rows(painted(rows, 20, 0)).topPx + paneHeightPx(view) - baseRowPx(view)
      target      = painted(rows, line, row)
      if rows(target).topPx > reach || rows.lift(target + 1).exists(_.topPx <= reach)
    yield s"columns=$columns: lands on ($line, $row) at ${rows(target).topPx}px, a screen less a row reaches ${reach}px"
    misses shouldBe empty
  }

  private def afterPageKey(state: AppState, event: TextEntryEvent): CursorPosition =
    val cache    = TestMeasure.wrapCache()
    val geometry = EditorGeometryProducer.forEvent(event, state, paneId, cache)
    val after    = EditorEventReducer.reduce(event, paneId, state, geometry).state
    buffer(after).editing.cursorPositions.head

  "PageDown in a rich document" should "move the caret one screen's height down, to the last row it reaches" in {
    val misses = for
      columns <- widths
      from   = CursorPosition(20, 0)
      base   = placedAt(columns, from)
      rows   = wholeDocument(base)
      start  = paintedAt(rows, from)
      reach  = rows(start).topPx + paneHeightPx(base)
      landed = afterPageKey(base, PageDown)
      target = paintedAt(rows, landed)
      if rows(target).topPx > reach || rows.lift(target + 1).exists(_.topPx <= reach)
    yield s"columns=$columns: lands on $landed at ${rows(target).topPx}px, a screen down reaches ${reach}px"
    misses shouldBe empty
  }

  "PageUp in a rich document" should "move the caret one screen's height up, to the first row it reaches" in {
    val misses = for
      columns <- widths
      from   = CursorPosition(40, 0)
      base   = placedAt(columns, from)
      rows   = wholeDocument(base)
      start  = paintedAt(rows, from)
      reach  = rows(start).topPx - paneHeightPx(base)
      landed = afterPageKey(base, PageUp)
      target = paintedAt(rows, landed)
      if rows(target).topPx < reach || (target > 0 && rows(target - 1).topPx >= reach)
    yield s"columns=$columns: lands on $landed at ${rows(target).topPx}px, a screen up reaches ${reach}px"
    misses shouldBe empty
  }
