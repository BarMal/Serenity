package com.serenity.ui.layout

import com.serenity.state.models.{Buffer, TextVisualLine}
import com.serenity.ui.renderer.FontSpec

/** How tall a word-wrapped row-mode pane's document paints, line by line: each line's rows stacked as the painter
  * stacks them ([[PaneRowBands]]), summed in an edit-following index. Where the view can rest at the document's end,
  * where the scrollbar puts the view and how long its thumb is are read from these pixels, not from a count of rows,
  * which a document of headings, drop caps and larger runs paints taller than (#1917).
  *
  * The index counts a line nobody has measured as one base line, so a long document's scrollbar is an estimate beyond
  * the lines measured so far, as its row count was.
  */
final class PaneHeights private (val linePx: VisualRowCounts, bands: PaneRowBands):

  def lineCount: Int = linePx.lineCount

  /** The height of one row of the buffer's own font. */
  def rowPx: Int = bands.lineHeightPx

  private def rowsIn(line: Int): Vector[TextVisualLine] = bands.rowsIn(line)

  /** From the top of `line`'s first band to the top of the text box of each of its rows. */
  private def textTops(line: Int): Vector[Int] =
    val rows = rowsIn(line)
    rows.scanLeft(0)(_ + bands.stacking.bandPx(_)).zip(rows).map((bandTop, row) => bandTop + row.spaceBeforePx)

  /** The pixels from the top of `line`'s first band to the top of row `row`'s text box. */
  def textTopWithin(line: Int, row: Int): Int = textTops(line).lift(row).getOrElse(0)

  /** The top that shows the document from `offsetPx` into `line`: the last row whose text starts at or above it, or,
    * `roundUp`, the first whose text starts at or below it -- the next line's first row when none of `line`'s does.
    */
  def topAt(line: Int, offsetPx: Int, roundUp: Boolean): (Int, Int) =
    val tops = textTops(line)
    if roundUp then
      tops.indexWhere(_ >= offsetPx) match
        case -1 if line + 1 < lineCount => (line + 1, 0)
        case -1                         => (line, math.max(0, tops.length - 1))
        case row                        => (line, row)
    else (line, math.max(0, tops.lastIndexWhere(_ <= offsetPx)))

  private def leadingPx: Int = rowsIn(0).headOption.fold(0)(_.spaceBeforePx)

  private def trailingPx: Int =
    if lineCount <= 0 then 0 else rowsIn(lineCount - 1).lastOption.fold(0)(_.spaceAfterPx)

  /** Where a pane `paneHeightPx` tall rests on the document's last screen: the earliest top that paints the last row
    * whole. A pane drops the space above its first row, so the document from that top's text to the last row's text box
    * fits the pane.
    */
  def lastScreen(paneHeightPx: Int): ScrollLimit =
    if lineCount <= 0 then ScrollLimit(0, 0)
    else
      val (line, offsetPx) = linePx.rowAbove(lineCount, math.max(1, paneHeightPx) + trailingPx)
      val (topLine, row)   = topAt(line, offsetPx, roundUp = true)
      ScrollLimit(topLine, row)

  /** `(line, row)`, or the last screen's top when it lies past that. The last screen is measured only for a top near
    * enough to the document's end to be past it: elsewhere the lines the pane is about to show already answer.
    */
  def clampedToLastScreen(line: Int, row: Int, paneHeightPx: Int): (Int, Int) =
    if overfillsPane(line, row, paneHeightPx) then (line, row) else lastScreen(paneHeightPx).clamp(line, row)

  /** Whether the text from `(line, row)` runs past a pane's bottom before the document's last line begins. */
  private def overfillsPane(line: Int, row: Int, paneHeightPx: Int): Boolean =
    line >= 0 && line < lineCount - 1 && textTops(line)
      .lift(row)
      .flatMap(textTopPx => linePx.rowBelow(line, textTopPx + math.max(1, paneHeightPx)))
      .exists((lineAtBottom, _) => lineAtBottom < lineCount - 1)

  /** The scrollbar's measure of this document: pixels from the first row's text to the last row's text box. */
  val placement: ScrollPlacement = new ScrollPlacement:
    def offsetOf(line: Int, row: Int): Int                          = textTopWithin(line, row)
    def topAt(line: Int, offset: Int, roundUp: Boolean): (Int, Int) = PaneHeights.this.topAt(line, offset, roundUp)
    def leading: Int                                                = leadingPx
    def trailing: Int                                               = trailingPx
    def rowUnits: Int                                               = rowPx

object PaneHeights:

  /** The heights of `buffer` wrapped at `wrapWidthPx` in `font`, as the pane paints it. `rows` must count the same
    * wrap: a line of plain ASCII text with no styling paints each of its rows one base line tall, so its height is read
    * off its row count -- which a row certificate can answer without wrapping it -- rather than off a wrap of its own.
    */
  def forBuffer(
    buffer: Buffer,
    wrapWidthPx: Int,
    font: FontSpec,
    cellMetricsOverride: Option[CellMetrics],
    forceCellLayout: Boolean,
    richText: RichTextContext,
    wrapCache: WrappedLineCache,
    rows: VisualRowCounts
  ): PaneHeights =
    val width = math.max(1, wrapWidthPx)
    val bands =
      PaneRowBands.forBuffer(
        buffer,
        width,
        font,
        cellMetricsOverride,
        forceCellLayout,
        wordWrapEnabled = true,
        richText,
        wrapCache
      )
    val content = buffer.document.content
    val uniform =
      richText.document.isEmpty && !richText.markdown.isActive && richText.virtualDropCaps.isEmpty
    def measure(line: Int): Int =
      val text = content.getLine(line).getOrElse("")
      if uniform && !richText.mayRestyleSource(text) && wrapCache.isPlainAscii(text) then
        rows.rowsIn(line) * bands.lineHeightPx
      else math.max(1, bands.rowsIn(line).iterator.map(bands.stacking.bandPx).sum)
    val key = BandHeightKey(
      VisualRowKey(
        buffer.id,
        width,
        font,
        cellMetricsOverride,
        forceCellLayout,
        richText.dropCapsEnabled,
        richText.fallback
      ),
      richText.proseScale,
      BandStacking.Rows,
      bands.lineHeightPx
    )
    val revision = ContentRevision(buffer.document.contentVersion, buffer.document.changesSince)
    PaneHeights(
      wrapCache.bandHeights(key, content, measure, VisualLineIndexStore.stampOf(richText), Some(revision)),
      bands
    )
