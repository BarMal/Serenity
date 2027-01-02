package com.serenity.ui.layout

import java.text.StringCharacterIterator

import com.ibm.icu.text.BreakIterator
import com.serenity.text.PrimitiveArrays
import com.serenity.ui.layout.TextCaretMeasurement.SegmentFit

/** What wrapping a logical line needs measured, computed once over a window of it rather than once per row: grapheme
  * boundaries from a single sweep and, for a measured layout, every character's glyph advance. Rows are then fitted and
  * shaped by arithmetic over those arrays; any row the arrays cannot answer exactly falls back to per-row measurement.
  * The window is bounded so a row-limited wrap of a huge line measures only what its rows can reach.
  */
final private[layout] class ParagraphMeasurement private (
    spec: WrappedLineKey,
    start: Int,
    end: Int,
    boundaries: Array[Int],
    val advances: Option[GlyphAdvances],
    val measuring: Option[MeasuredBy],
    breaks: BoundaryScratch
):
  import ParagraphMeasurement.*

  /** Characters whose glyph advances this window measured. */
  def measuredChars: Int = if advances.isDefined then end - start else 0

  /** This window, or a fresh one from `from` when the next row could run past its end. */
  def coveringRowAt(from: Int, rowsLeft: Int): ParagraphMeasurement =
    val budget = rowBudget(spec)
    if from >= start && (end == spec.text.length || from + budget <= end) then this
    else ParagraphMeasurement(spec, from, rowsLeft, measuring, breaks)

  /** A row's caret-stop offsets from its start. Agrees with sweeping the row alone whenever the row both starts and
    * ends on this window's boundaries, since grapheme rules never look back past a boundary; a row cut mid-cluster (a
    * forced break inside an emoji sequence) is swept alone.
    */
  def graphemeOffsets(from: Int, until: Int): IArray[Int] =
    val first = java.util.Arrays.binarySearch(boundaries, from)
    if from < start || until > end || first < 0 || java.util.Arrays.binarySearch(boundaries, until) < 0 then
      graphemeBoundaryOffsets(spec.text.substring(from, until), breaks)
    else
      @annotation.tailrec
      def lastInside(index: Int): Int =
        if index + 1 < boundaries.length && boundaries(index + 1) < until then lastInside(index + 1) else index
      val count   = lastInside(first) - first + 1
      val offsets = new Array[Int](count + 1)
      (0 until count).foreach(index => offsets(index) = boundaries(first + index) - from)
      offsets(count) = until - from
      IArray.unsafeFromArray(offsets)

  /** The row fit the per-row exact search would find, read from the measured advances -- or `None` when the candidate
    * leaves the window, holds a character whose shaping depends on its neighbours beyond a kerning pair, or lands too
    * near the width for float rounding between the two measurements to be ruled out.
    */
  /** A candidate's carets and edges with its tabs at their stops, which the exact search applies the same way. */
  private def tabStopped(
    from: Int,
    limit: Int,
    carets: IArray[Float],
    edges: IArray[Float]
  ): (IArray[Float], IArray[Float]) =
    val tab = spec.text.indexOf('\t', from)
    measuring match
      case Some(by) if tab >= 0 && tab < from + limit =>
        MeasuredTabStops.applied(spec.text.substring(from, from + limit), carets, edges, spec.resolver, by.measurer)
      case _ => (carets, edges)

  def measuredFit(from: Int, panelWidthPx: Int, givenBackPx: Float = 0.0f): Option[SegmentFit] =
    val remaining = spec.text.length - from
    val width     = panelWidthPx.toFloat + givenBackPx
    // A candidate ending where no row may end would be refused; its length is arbitrary, so it goes on past it.
    @annotation.tailrec
    def pastLigature(limit: Int): Int =
      if limit < remaining && from + limit < end && advances.exists(_.cannotEndAt(from - start + limit)) then
        pastLigature(limit + 1)
      else limit
    @annotation.tailrec
    def loop(candidate: Int): Option[SegmentFit] =
      val limit = pastLigature(candidate)
      advances match
        case Some(measured) if from + limit <= end && measured.isMeasurable(from - start, from - start + limit) =>
          val summed       = measured.caretsFrom(from - start, limit)
          val (raw, edges) = tabStopped(from, limit, summed, measured.trailingEdges(summed, from - start))
          val last         = raw(limit)
          if math.abs(last - width) < DecisionGuardPx then None
          else if limit >= remaining || PrimitiveArrays.exists(edges)(_ > width) then
            settledFit(
              raw,
              edges,
              measured.kerningsFrom(from - start, limit),
              IArray.from((1 until limit).filter(cut => measured.cannotEndAt(from - start + cut))),
              limit,
              width
            )
          else loop(math.min(remaining, math.max(limit + 1, limit * 2)))
        case _ => None
    loop(math.min(remaining, initialCandidateLength(panelWidthPx, spec.cellMetrics)))

private[layout] object ParagraphMeasurement:

  /** Comfortably above the largest gap seen between summed glyph advances and shaped glyph positions (under 0.01px). */
  private[layout] val DecisionGuardPx = 0.05f

  private[layout] val MaxWindowChars = 16384

  def apply(
    spec: WrappedLineKey,
    from: Int,
    rowsLeft: Int,
    measuring: Option[MeasuredBy],
    breaks: BoundaryScratch
  ): ParagraphMeasurement =
    val budget = rowBudget(spec).toLong
    val wanted = math.max(budget, math.min(MaxWindowChars.toLong, rowsLeft.toLong * budget))
    val end    = math.min(spec.text.length.toLong, from + wanted).toInt
    val advances = measuring.map(measured =>
      GlyphAdvances.measure(spec.text, from, end, spec.baseColumn, spec.resolver, measured.measurer)
    )
    new ParagraphMeasurement(spec, from, end, boundariesOf(spec.text, from, end, breaks), advances, measuring, breaks)

  /** A window over the whole of `spec.text` whose advances were assembled rather than measured in one sweep. It holds
    * no grapheme boundaries, so every row sweeps its own, which agrees with reading them off a window's boundaries.
    */
  def assembled(
    spec: WrappedLineKey,
    advances: Option[GlyphAdvances],
    measuring: Option[MeasuredBy],
    breaks: BoundaryScratch
  ): ParagraphMeasurement =
    new ParagraphMeasurement(spec, 0, spec.text.length, Array.empty[Int], advances, measuring, breaks)

  /** The first candidate the per-row search measures, in characters. */
  def initialCandidateLength(panelWidthPx: Int, cellMetrics: CellMetrics): Int =
    math.max(16, panelWidthPx / math.max(1, cellMetrics.charWidth) + 32)

  private def rowBudget(spec: WrappedLineKey): Int = 2 * initialCandidateLength(spec.panelWidthPx, spec.cellMetrics)

  def graphemeBoundaryOffsets(text: String, breaks: BoundaryScratch): IArray[Int] =
    IArray.unsafeFromArray(boundariesOf(text, 0, text.length, breaks))

  /** ASCII text with no carriage return has a grapheme boundary before every character: the only ASCII sequence the
    * boundary rules join is a carriage return and a line feed.
    */
  private def isGraphemePerChar(text: String, from: Int, until: Int): Boolean =
    @annotation.tailrec
    def scan(index: Int): Boolean =
      index >= until || (text.charAt(index) < '\u0080' && text.charAt(index) != '\r' && scan(index + 1))
    scan(from)

  private def boundariesOf(text: String, from: Int, until: Int, scratch: BoundaryScratch): Array[Int] =
    if isGraphemePerChar(text, from, until) then Array.range(from, until + 1)
    else icuBoundariesOf(text, from, until, scratch)

  private def icuBoundariesOf(text: String, from: Int, until: Int, scratch: BoundaryScratch): Array[Int] =
    val breaks = scratch.characterBreaks
    breaks.setText(StringCharacterIterator(text, from, until, from))
    val found = new Array[Int](until - from + 1)
    @annotation.tailrec
    def collect(count: Int, boundary: Int): Int =
      if boundary == BreakIterator.DONE then count
      else
        found(count) = boundary
        collect(count + 1, breaks.next())
    java.util.Arrays.copyOf(found, collect(0, breaks.first()))

  /** Mirrors the per-row search's stopping rule over the candidate's trailing edges. */
  private def settledFit(
    raw: IArray[Float],
    edges: IArray[Float],
    kerning: IArray[Float],
    ligatureCuts: IArray[Int],
    limit: Int,
    width: Float
  ): Option[SegmentFit] =
    val firstOver  = PrimitiveArrays.indexWhere(edges)(_ > width)
    val maxFitting = if firstOver < 0 then limit else firstOver - 1
    val nearFit    = maxFitting >= 0 && width - edges(maxFitting) < DecisionGuardPx
    val nearOver   = firstOver >= 0 && edges(firstOver) - width < DecisionGuardPx
    Option.unless(nearFit || nearOver)(SegmentFit(math.max(1, maxFitting), Some(raw), kerning, ligatureCuts))
