package com.serenity.state.manager

import com.serenity.state.manager.PlacementMemo.{Entry, RowBand}
import com.serenity.state.models.{Buffer, CursorPosition, Document, TextVisualLine, Viewport}
import com.serenity.ui.layout.PaneRowBands

/** Answers a placement from the input path's [[PlacementMemo]] when the key cannot have moved the view, so typing
  * mid-pane does not walk the rows between the pane's top and the caret on every key.
  *
  * The view stays put while the caret's text box sits `MarginRows` clear of the pane's edges, read off a walk up from
  * the caret to the current top. An edit confined to the caret's line leaves every row above that line as it was, so
  * the walk's length to the line's first row is the one the memo measured; with the line's own rows unchanged too, the
  * caret's distance below the top is that length plus its row's offset within the line. The shortcut answers only then,
  * and only where nothing else the full placement reads could differ: word wrap on, no typewriter scrolling, no bottom
  * clamp, and none of the views whose rows depend on other lines (Markdown's live and read views, a rich-text
  * document).
  */
private[manager] object CursorPlacementShortcut:

  /** The full placement's result for `buffer`'s caret when the memo shows the key cannot have moved the view. */
  def attempt(
    placements: Option[PlacementMemo],
    buffer: Buffer,
    cursor: CursorPosition,
    cursorRow: Int,
    inputs: PlacementMemo.Inputs,
    bands: PaneRowBands,
    eligible: Boolean,
    lastScreenFromLine: Int
  ): Option[Viewport] =
    val viewport = buffer.viewport
    for
      memo  <- placements
      entry <- memo.entryFor(buffer.id)
      if eligible && entry.inputs == inputs && entry.caretLine == cursor.line
      if sameView(entry.viewport, viewport) && viewport.topLine < cursor.line && viewport.topLine < lastScreenFromLine
      if editedOnlyOnLine(entry.document, buffer.document, cursor.line)
      rows = bands.rowsIn(cursor.line)
      if rows.indices.contains(cursorRow) && bandsOf(rows, bands) == entry.caretLineBands
      caretBoxPx = bands.textBoxPx(PaneRowBands.Row(cursor.line, cursorRow))
      if clearOfEdges(entry.lineTopPx + offsetWithinLine(rows, bands, cursorRow), caretBoxPx, inputs, bands)
    yield
      val placed = viewport.copy(leftColumn = 0)
      memo.remember(entry.copy(document = buffer.document, viewport = placed))
      memo.shortcutTaken()
      placed

  /** Remembers a measured placement the next key can answer from: one that left the view where it was, with the caret
    * shown `shownAtPx` below the top, on a line below the top line.
    */
  def remember(
    placements: Option[PlacementMemo],
    buffer: Buffer,
    cursor: CursorPosition,
    cursorRow: Int,
    inputs: PlacementMemo.Inputs,
    bands: PaneRowBands,
    eligible: Boolean,
    placed: Viewport,
    shownAtPx: Option[Int]
  ): Unit =
    for
      memo  <- placements
      shown <- shownAtPx
      if eligible && placed.topLine < cursor.line
      rows = bands.rowsIn(cursor.line)
      if rows.indices.contains(cursorRow)
    do
      memo.remember(
        Entry(
          buffer.id,
          buffer.document,
          inputs,
          placed,
          cursor.line,
          bandsOf(rows, bands),
          shown - offsetWithinLine(rows, bands, cursorRow)
        )
      )

  private def sameView(remembered: Viewport, incoming: Viewport): Boolean =
    remembered.copy(placement = incoming.placement) == incoming

  /** Whether `after` differs from `before` only within `line`, with the same lines either side of it. */
  private def editedOnlyOnLine(before: Document, after: Document, line: Int): Boolean =
    val text = before.content
    after.content.newlineCount == text.newlineCount && after.changeFrom(before).exists { change =>
      change.oldEnvelope.forall { (from, to) =>
        val start = text.lineColumnToOffset(line, 0)
        val end   = if line < text.newlineCount then text.lineColumnToOffset(line + 1, 0) - 1 else text.weight
        from >= start && to <= end
      }
    }

  private def bandsOf(rows: Vector[TextVisualLine], bands: PaneRowBands): Vector[RowBand] =
    rows.map(row => RowBand(row.spaceBeforePx, bands.stacking.textBoxPx(row), row.spaceAfterPx))

  /** How far below the top of its line's first row `row`'s text box paints, stacked as [[PaneRowBands.tops]] does. */
  private def offsetWithinLine(rows: Vector[TextVisualLine], bands: PaneRowBands, row: Int): Int =
    rows
      .take(row + 1)
      .sliding(2)
      .collect {
        case Vector(earlier, later) =>
          later.spaceBeforePx + bands.stacking.textBoxPx(earlier) + earlier.spaceAfterPx
      }
      .sum

  /** The full placement's test for leaving the view where it is. */
  private def clearOfEdges(offsetPx: Int, caretBoxPx: Int, inputs: PlacementMemo.Inputs, bands: PaneRowBands): Boolean =
    val room   = inputs.paneHeightPx - caretBoxPx
    val margin = math.max(0, math.min(CursorViewport.MarginRows * bands.lineHeightPx, room / 2))
    offsetPx >= margin && offsetPx <= room - margin
