package com.serenity.ui.layout

import com.serenity.markdown.MarkdownInlineSpans
import com.serenity.richtext.RichTextDocument
import com.serenity.state.models.{IndentationSettings, MeasuredRow}
import com.serenity.text.fallback.FontSlot
import com.serenity.text.{PrimitiveArrays, TextEditing}
import com.serenity.ui.openings.ParagraphRoles
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.{HeadingSettings, MarkdownInlineStyling, RichTextStyling, TextStyle}

/** Caret-stop measurement for one logical line: which font each column measures with, and the x position of every caret
  * boundary under either the fixed cell grid or the measured (proportional/ligature/rich) path. Pure geometry over a
  * line of text -- `TextLayoutSnapshot` composes these into visual lines and wraps them.
  */
private[layout] object TextCaretMeasurement:

  /** The font a single buffer-line column is measured/drawn with, over the buffer's base font. A `hidden` run stays in
    * the line's text but has no width, so it neither advances the line nor takes a caret stop of its own. The
    * resolver's `extraAdvances` are the dual: a column that is wider than its glyph by that many pixels, which a table
    * uses to pad a cell out to its column. A run with a non-primary `slot` is drawn in a fallback font because the
    * line's own font has no glyph for it; `fixedLinePitch` keeps such runs out of a row's height, as a code buffer's
    * rows do not grow for them. A positive `wideCellPx` is the cell a code line is laid out on: each character the
    * terminal counts as two cells ([[CharWidth]]) takes exactly two of them, whatever font draws it, and each one-cell
    * character a fallback font draws takes exactly one. A run's slot `n` names `fallbackFamilies(n - 1)`.
    */
  final private[layout] case class ColumnFontRun(
      startColumn: Int,
      endColumn: Int,
      font: FontSpec,
      hidden: Boolean = false,
      slot: FontSlot = FontSlot.Primary
  )

  /** The columns `runs` start and end at, in the order they are listed. */
  private[layout] def edgesOf(runs: Vector[ColumnFontRun]): Array[Int] =
    val edges = new Array[Int](2 * runs.length)
    runs.indices.foreach { index =>
      edges(2 * index) = runs(index).startColumn
      edges(2 * index + 1) = runs(index).endColumn
    }
    edges

  /** `[startColumn, endColumn)` measured in one `font`, or not at all when `hidden`. */
  final private[layout] case class FontSpan(startColumn: Int, endColumn: Int, font: FontSpec, hidden: Boolean)

  /** Per-logical-line font lookup for the measured path: maps an absolute buffer column to its run's scaled font, and
    * reports a visual line's height/ascent from the highest ascent and deepest descent of the runs covering it.
    * Non-rich lines carry no runs and fall back to the base font everywhere, reproducing the old single-font behaviour
    * exactly.
    */
  final private[layout] case class LineFontResolver(
      baseFont: FontSpec,
      runs: Vector[ColumnFontRun],
      extraAdvances: Map[Int, Float] = Map.empty,
      tabSize: Int = IndentationSettings.DefaultTabSize,
      fixedLinePitch: Boolean = false,
      wideCellPx: Float = 0.0f,
      fallbackFamilies: Vector[String] = Vector.empty,
      // A read-mode table row on a cell grid: wrapped within its columns rather than as a run (see TableRowWrap).
      table: Option[TableCells] = None,
      // Where a measured slice that starts mid-line sits from the line's start, so its tab stops stay put as it scrolls.
      tabOriginPx: Float = 0.0f
  ):
    def withTabSize(size: Int): LineFontResolver =
      if size == tabSize then this else copy(tabSize = size)

    val hasHidden: Boolean = runs.exists(_.hidden)

    val hasFallback: Boolean = runs.exists(_.slot != FontSlot.Primary)

    /** Whether the runs are sorted and disjoint, which is what lets [[runAt]] bisect. Overlapping or unordered runs
      * keep the first-listed-wins scan, so the answer never depends on how the runs happened to be supplied.
      */
    private val bisectable: Boolean =
      @annotation.tailrec
      def orderedFrom(index: Int): Boolean =
        index >= runs.length || {
          val run = runs(index)
          run.startColumn <= run.endColumn && (index == 0 || runs(index - 1).endColumn <= run.startColumn) &&
          orderedFrom(index + 1)
        }
      orderedFrom(0)

    /** Every column a run starts or ends at, ascending: the places a line's font can change. */
    private lazy val boundaries: IArray[Int] = PrimitiveArrays.sortedDistinct(edgesOf(runs))

    private[layout] def runAt(column: Int): Option[ColumnFontRun] =
      val index = runIndexAt(column)
      Option.when(index >= 0)(runs(index))

    /** Where in `runs` the run over `column` is, or `-1`: what walks a whole line asks this, so it allocates nothing.
      */
    private def runIndexAt(column: Int): Int =
      if bisectable then
        val latestStart = lastIndexWhere(runs.length)(runs(_).startColumn <= column)
        if latestStart >= 0 && column < runs(latestStart).endColumn then latestStart else -1
      else runs.indexWhere(run => column >= run.startColumn && column < run.endColumn)

    /** The greatest index below `size` satisfying `holds`, or `-1`, for a predicate that holds on a prefix. */
    private def lastIndexWhere(size: Int)(holds: Int => Boolean): Int =
      @annotation.tailrec
      def narrow(low: Int, high: Int): Int =
        if low >= high then low - 1
        else
          val middle = (low + high) >>> 1
          if holds(middle) then narrow(middle + 1, high) else narrow(low, middle)
      narrow(0, size)

    def fontAt(column: Int): FontSpec =
      runAt(column).map(_.font).getOrElse(baseFont)

    def isFallbackAt(column: Int): Boolean =
      hasFallback && runAt(column).exists(_.slot != FontSlot.Primary)

    /** `[startColumn, endColumn)` cut into maximal ranges of one font each, hidden ranges kept apart. */
    def fontRuns(startColumn: Int, endColumn: Int): Vector[FontSpan] =
      val last                        = math.max(startColumn, endColumn)
      val spans                       = Vector.newBuilder[FontSpan]
      def fontOf(run: Int): FontSpec  = if run < 0 then baseFont else runs(run).font
      def hiddenOf(run: Int): Boolean = run >= 0 && runs(run).hidden
      @annotation.tailrec
      def extend(from: Int, run: Int, edge: Int): Unit =
        if edge >= boundaries.length || boundaries(edge) >= endColumn then
          spans += FontSpan(from, last, fontOf(run), hiddenOf(run))
        else
          val cut  = boundaries(edge)
          val next = runIndexAt(cut)
          if fontOf(next) == fontOf(run) && hiddenOf(next) == hiddenOf(run) then extend(from, run, edge + 1)
          else
            spans += FontSpan(from, cut, fontOf(run), hiddenOf(run))
            extend(cut, next, edge + 1)
      if startColumn != endColumn then
        val first       = math.min(startColumn, endColumn)
        val firstInside = lastIndexWhere(boundaries.length)(boundaries(_) <= startColumn) + 1
        extend(first, runIndexAt(first), firstInside)
      spans.result()

    /** Which of the `count` columns from `startColumn` are hidden. */
    def hiddenMask(startColumn: Int, count: Int): Array[Boolean] =
      val mask = new Array[Boolean](count)
      runs.filter(_.hidden).foreach { run =>
        (math.max(run.startColumn, startColumn) until math.min(run.endColumn, startColumn + count))
          .foreach(column => mask(column - startColumn) = true)
      }
      mask

    def isHidden(column: Int): Boolean = hasHidden && runAt(column).exists(_.hidden)

    /** The runs of each slot over `[startColumn, endColumn)` as `(startColumn, endColumn, slot)`, empty when every
      * column is drawn in the line's own font.
      */
    def slotRuns(startColumn: Int, endColumn: Int): Vector[(Int, Int, FontSlot)] =
      if !hasFallback then Vector.empty
      else
        runs.collect {
          case run if run.slot != FontSlot.Primary && run.endColumn > startColumn && run.startColumn < endColumn =>
            (math.max(run.startColumn, startColumn), math.min(run.endColumn, endColumn), run.slot)
        }

    private def leavesColumnsToBaseFont(startColumn: Int, endColumn: Int): Boolean =
      val covered = runs.foldLeft(0) { (sum, run) =>
        sum + math.max(0, math.min(run.endColumn, endColumn) - math.max(run.startColumn, startColumn))
      }
      covered < endColumn - startColumn

    def lineMetrics(extents: FontLineExtents, startColumn: Int, endColumn: Int): (Int, Int) =
      if runs.isEmpty then
        // Every row of a line with no runs comes here (#2445): the fold below over just the base font, without
        // collecting a vector of one.
        val extent = extents.of(baseFont)
        val ascent = math.max(1, extent.ascentPx)
        (ascent + math.max(0, extent.descentPx), ascent)
      else lineMetricsOfRuns(extents, startColumn, endColumn)

    private def lineMetricsOfRuns(extents: FontLineExtents, startColumn: Int, endColumn: Int): (Int, Int) =
      val covering = runs.collect {
        case run
            if !run.hidden && run.endColumn > startColumn && run.startColumn < endColumn &&
              !(fixedLinePitch && run.slot != FontSlot.Primary) =>
          run.font
      }
      val needsBase = covering.isEmpty || (hasFallback && leavesColumnsToBaseFont(startColumn, endColumn))
      val fonts     = if needsBase then baseFont +: covering else covering
      val (maxAscent, maxDescent) = fonts.foldLeft((1, 0)) {
        case ((ascent, descent), font) =>
          val extent = extents.of(font)
          (math.max(ascent, extent.ascentPx), math.max(descent, extent.descentPx))
      }
      (maxAscent + maxDescent, maxAscent)

  /** A resolver with no per-run fonts: every column measures with the one base font, reproducing the pre-rich
    * single-font behaviour. Used by the plain-text measurement helpers that carry no rich document.
    */
  private[layout] def singleFontResolver(
    font: FontSpec,
    tabSize: Int = IndentationSettings.DefaultTabSize
  ): LineFontResolver =
    LineFontResolver(font, Vector.empty, tabSize = tabSize)

  private[layout] def resolverForLine(
    baseFont: FontSpec,
    richDocument: Option[RichTextDocument],
    bufferLine: Int,
    lineLength: Int,
    proseScale: Float,
    headings: HeadingSettings = HeadingSettings.default,
    roles: ParagraphRoles = ParagraphRoles.enabled
  ): LineFontResolver =
    val runs = richDocument match
      case Some(document) =>
        RichTextStyling
          .styledFontSpans(document, bufferLine, 0, lineLength, proseScale, headings, roles)
          .foldLeft((0, Vector.empty[ColumnFontRun])) {
            case ((offset, acc), span) =>
              val end = offset + span.text.length
              (end, acc :+ ColumnFontRun(offset, end, StyledSpecs.of(baseFont, span.style)))
          }
          ._2
          .toVector
      case None => Vector.empty
    LineFontResolver(baseFont, runs)

  /** The stops a click or a vertical move can land on, by x: a stop before a hidden column shares its x with the stop
    * after it, so it would only ever compete with a column the writer can see. A row's last stop stays, so a row of
    * nothing but hidden columns still has somewhere to land.
    */
  private[layout] def landableStops(
    xs: IArray[Float],
    offsets: IArray[Int],
    startColumn: Int,
    resolver: LineFontResolver
  ): (IArray[Float], IArray[Int]) =
    val last = xs.length - 1
    val landable =
      IArray.from(
        (0 until xs.length).filter(index => index == last || !resolver.isHidden(startColumn + offsets(index)))
      )
    MeasuredRow.orderedByX(landable.map(xs(_)), landable.map(offsets(_)))

  /** The resolver for a Markdown line whose emphasis, code and heading `runs` are restyled: the decorated stretches
    * measure in their own fonts, every other column in `baseFont`, and the delimiter characters are hidden when
    * `hideMarkers`.
    */
  private[layout] def markdownResolver(
    baseFont: FontSpec,
    lineLength: Int,
    runs: Vector[MarkdownInlineSpans.Run],
    hideMarkers: Boolean,
    baseIsMonospaced: Boolean,
    headings: HeadingSettings
  ): LineFontResolver =
    val base = baseFont
    def runFor(run: MarkdownInlineSpans.Run): ColumnFontRun =
      if run.isMarker then ColumnFontRun(run.startColumn, run.endColumn, base, hidden = hideMarkers)
      else
        ColumnFontRun(
          run.startColumn,
          run.endColumn,
          StyledSpecs.of(
            baseFont,
            MarkdownInlineStyling.textStyle(run.style, baseIsMonospaced, baseFont.sizePt, headings)
          )
        )
    val (covered, columnRuns) = runs.foldLeft((0, Vector.empty[ColumnFontRun])) {
      case ((from, acc), run) =>
        val gap = Option.when(run.startColumn > from)(ColumnFontRun(from, run.startColumn, base))
        (run.endColumn, acc ++ gap :+ runFor(run))
    }
    LineFontResolver(base, columnRuns ++ Option.when(covered < lineLength)(ColumnFontRun(covered, lineLength, base)))

  /** The resolver for a line of highlighted Markdown source: its `faces` in their own fonts, the rest in `baseFont`. */
  private[layout] def sourceResolver(
    baseFont: FontSpec,
    lineLength: Int,
    faces: Vector[(Int, Int, TextStyle)]
  ): LineFontResolver =
    val (covered, runs) = faces.foldLeft((0, Vector.empty[ColumnFontRun])) {
      case ((from, acc), (start, end, style)) =>
        val gap = Option.when(start > from)(ColumnFontRun(from, start, baseFont))
        (end, acc ++ gap :+ ColumnFontRun(start, end, StyledSpecs.of(baseFont, style)))
    }
    val rest = Option.when(runs.nonEmpty && covered < lineLength)(ColumnFontRun(covered, lineLength, baseFont))
    LineFontResolver(baseFont, runs ++ rest)

  private[layout] def caretXs(
    text: String,
    absoluteStartColumn: Int,
    resolver: LineFontResolver,
    measuring: Option[MeasuredBy],
    cellMetrics: CellMetrics
  ): IArray[Float] =
    measuring match
      case _ if text.isEmpty => IArray(0.0f)
      case None =>
        val charWidth = cellMetrics.charWidth.toFloat
        if resolver.hasHidden || resolver.extraAdvances.nonEmpty then
          HiddenCellCarets.caretXs(text, charWidth, resolver, cellMetrics.displayWidthAware, absoluteStartColumn)
        else if cellMetrics.displayWidthAware then displayWidthCaretXs(text, charWidth, resolver.tabSize)
        else uniformCaretXs(text, charWidth, resolver.tabSize)
      case Some(measurer) =>
        normalizeCollapsedCarets(
          rawMeasuredCaretXs(text, absoluteStartColumn, resolver, measurer),
          resolver,
          absoluteStartColumn
        )

  /** Each character's caret plus the run's full advance, before [[normalizeCollapsedCarets]]: summed glyph advances and
    * pair kerning when every character is measurable (see [[GlyphAdvances]]), the glyphs of a shaped stretch otherwise
    * (see [[ExactCaretXs]]).
    */
  private[layout] def rawMeasuredCaretXs(
    text: String,
    absoluteStartColumn: Int,
    resolver: LineFontResolver,
    measuring: MeasuredBy
  ): IArray[Float] =
    if text.isEmpty then IArray(0.0f)
    else
      val advances =
        if measuring.measurer.mayMeasureByAdvances(text) then
          Some(GlyphAdvances.measure(text, 0, text.length, absoluteStartColumn, resolver, measuring.measurer))
        else None
      advances.filter(_.isMeasurable(0, text.length)) match
        case Some(measured) =>
          MeasuredTabStops.appliedToCarets(text, measured.caretsFrom(0, text.length), resolver, measuring.measurer)
        case None => ExactCaretXs.layoutCaretXs(text, absoluteStartColumn, resolver, measuring)

  /** How many characters of a row fit, plus -- when they came from summed advances -- the candidate's raw carets, so
    * the chosen row reuses them instead of being measured a second time. A kerned character's caret already holds the
    * kerning of the one before it, which a row ending there does not feel, so `kerningAfter` holds the pull of each
    * candidate character on its successor, for a row cut short of the candidate. `ligatureCuts` are the prefix lengths
    * no row may end at (see [[GlyphAdvances.cannotEndAt]]), whose carets a row ending there would not share.
    */
  final private[layout] case class SegmentFit(
      length: Int,
      reusableRawCarets: Option[IArray[Float]] = None,
      kerningAfter: IArray[Float] = IArray.empty[Float],
      ligatureCuts: IArray[Int] = IArray.empty[Int]
  ):

    def caretXsForPrefix(
      prefixLength: Int,
      resolver: LineFontResolver,
      absoluteStartColumn: Int
    ): Option[IArray[Float]] =
      reusableRawCarets
        .filter(raw => raw.length > prefixLength && !ligatureCuts.contains(prefixLength))
        .map { raw =>
          val prefix = raw.take(prefixLength + 1)
          val kerning =
            if prefixLength > 0 && prefixLength < raw.length - 1 then kerningAfter(prefixLength - 1) else 0.0f
          normalizeCollapsedCarets(
            if kerning == 0.0f then prefix else prefix.updated(prefixLength, prefix(prefixLength) - kerning),
            resolver,
            absoluteStartColumn
          )
        }

  private[layout] def fittingSegment(
    paragraph: ParagraphMeasurement,
    line: String,
    from: Int,
    panelWidthPx: Int,
    absoluteStartColumn: Int,
    spec: WrappedLineKey,
    givenBackPx: Float = 0.0f
  ): SegmentFit =
    val cellMetrics = spec.cellMetrics
    paragraph.measuring match
      case None =>
        val charWidth = math.max(1, cellMetrics.charWidth)
        val widthPx   = panelWidthPx + math.round(givenBackPx)
        if spec.resolver.hasHidden || spec.resolver.extraAdvances.nonEmpty then
          SegmentFit(
            HiddenCellCarets.fittingSegmentLength(
              line,
              from,
              widthPx,
              charWidth,
              spec.resolver,
              cellMetrics.displayWidthAware,
              absoluteStartColumn - from
            )
          )
        else if cellMetrics.displayWidthAware then
          SegmentFit(fittingDisplayWidthSegmentLength(line, from, widthPx, charWidth, spec.resolver.tabSize))
        else SegmentFit(fittingUniformSegmentLength(line, from, widthPx, charWidth, spec.resolver.tabSize))
      case Some(measuring) =>
        paragraph
          .measuredFit(from, panelWidthPx, givenBackPx)
          .getOrElse(
            fittingMeasuredSegment(
              line,
              from,
              panelWidthPx,
              givenBackPx,
              absoluteStartColumn,
              spec.resolver,
              cellMetrics,
              measuring
            )
          )

  /** The exact search: lays out ever-longer candidates until one overflows the row. */
  private def fittingMeasuredSegment(
    line: String,
    from: Int,
    panelWidthPx: Int,
    givenBackPx: Float,
    absoluteStartColumn: Int,
    resolver: LineFontResolver,
    cellMetrics: CellMetrics,
    measuring: MeasuredBy
  ): SegmentFit =
    val remainingLength = line.length - from
    val width           = panelWidthPx.toFloat + givenBackPx

    // Half a character is not shaped in the fonts the whole one is, so a candidate ends between characters.
    @annotation.tailrec
    def loop(candidate: Int): SegmentFit =
      val limit = TextEditing.nextGraphemeBoundary(line, from + candidate - 1) - from
      val stops = ExactCaretXs.layoutStops(line.substring(from, from + limit), absoluteStartColumn, resolver, measuring)
      // A row fits when its own trailing edge does, which no kerning with the next row's first character moves.
      val edges      = normalizeCollapsedCarets(stops.edges, resolver, absoluteStartColumn)
      val firstOver  = PrimitiveArrays.indexWhere(edges)(_ > width)
      val maxFitting = if firstOver < 0 then limit else math.max(0, firstOver - 1)
      if limit >= remainingLength || edges(limit) > width || maxFitting < limit then SegmentFit(math.max(1, maxFitting))
      else loop(math.min(remainingLength, math.max(limit + 1, limit * 2)))

    loop(math.min(remainingLength, ParagraphMeasurement.initialCandidateLength(panelWidthPx, cellMetrics)))

  /** Caret stops for a display-width-aware cell grid: each codepoint advances by its own cell count ([[CharWidth]])
    * rather than one cell per character, so the stops agree with the cells `TerminalScreenBuffer` actually paints. A
    * surrogate pair or other multi-codepoint cluster contributes one advance across its char indices ([[CharWidth]]
    * gives an emoji cluster two cells); the indices inside it are never a grapheme boundary (see
    * [[ParagraphMeasurement.graphemeBoundaryOffsets]]) and so never a caret stop, and taking the cluster's trailing
    * edge there keeps the sequence non-decreasing for the callers that index it by raw column.
    */
  private[layout] def displayWidthCaretXs(
    text: String,
    charWidth: Float,
    tabSize: Int = IndentationSettings.DefaultTabSize
  ): IArray[Float] =
    val stops = new Array[Float](text.length + 1)
    @annotation.tailrec
    def loop(index: Int, cells: Int): Unit =
      if index >= text.length then stops(index) = cells * charWidth
      else
        val end      = CharWidth.clusterEnd(text, index)
        val advanced = cells + clusterAdvance(text, index, end, cells, tabSize)
        stops(index) = cells * charWidth
        java.util.Arrays.fill(stops, index + 1, end, advanced * charWidth)
        loop(end, advanced)

    loop(0, 0)
    IArray.unsafeFromArray(stops)

  /** The cells the cluster `text[from, until)` takes at cell `column`: a tab spans to the next stop, anything else its
    * [[CharWidth.ofCluster]].
    */
  private[layout] def clusterAdvance(text: String, from: Int, until: Int, column: Int, tabSize: Int): Int =
    val codePoint = text.codePointAt(from)
    if until == from + Character.charCount(codePoint) then TabStops.advance(codePoint, column, tabSize)
    else CharWidth.ofCluster(text, from, until)

  /** Caret stops for a grid where every character takes one cell and a tab takes its stop's worth. */
  private[layout] def uniformCaretXs(text: String, charWidth: Float, tabSize: Int): IArray[Float] =
    if text.indexOf('\t') < 0 then IArray.tabulate(text.length + 1)(index => index * charWidth)
    else
      val stops = new Array[Float](text.length + 1)
      @annotation.tailrec
      def loop(index: Int, cells: Int): Unit =
        stops(index) = cells * charWidth
        if index < text.length then
          loop(index + 1, cells + (if text.charAt(index) == '\t' then TabStops.cellsAt(cells, tabSize) else 1))

      loop(0, 0)
      IArray.unsafeFromArray(stops)

  /** How many characters of `line` from `from` fit `panelWidthPx` on a grid of one-cell characters and tab stops. Only
    * the first `panelWidthPx / charWidth` characters can matter, since every character takes at least a cell.
    */
  private[layout] def fittingUniformSegmentLength(
    line: String,
    from: Int,
    panelWidthPx: Int,
    charWidth: Int,
    tabSize: Int
  ): Int =
    val cellsAvailable = panelWidthPx / charWidth
    val candidates     = math.min(line.length - from, cellsAvailable)

    @annotation.tailrec
    def hasTab(index: Int): Boolean =
      index < from + candidates && (line.charAt(index) == '\t' || hasTab(index + 1))

    @annotation.tailrec
    def fitting(index: Int, usedCells: Int): Int =
      if index >= line.length then index
      else
        val advance = if line.charAt(index) == '\t' then TabStops.cellsAt(usedCells, tabSize) else 1
        if usedCells + advance > cellsAvailable then index else fitting(index + 1, usedCells + advance)

    if hasTab(from) then math.max(1, fitting(from, 0) - from) else math.max(1, candidates)

  /** How many characters of `text`, starting at `from`, fit in `panelWidthPx` when each glyph costs its own cells.
    * Never splits a wide glyph across the wrap boundary, nor a grapheme cluster; like the uniform-advance branch it
    * always consumes at least one cluster, so wrapping makes progress even in a panel narrower than one cell.
    */
  private[layout] def fittingDisplayWidthSegmentLength(
    text: String,
    from: Int,
    panelWidthPx: Int,
    charWidth: Int,
    tabSize: Int = IndentationSettings.DefaultTabSize
  ): Int =
    @annotation.tailrec
    def loop(index: Int, usedCells: Int): Int =
      if index >= text.length then index
      else
        val end     = CharWidth.clusterEnd(text, index)
        val advance = clusterAdvance(text, index, end, usedCells, tabSize)
        if (usedCells + advance) * charWidth > panelWidthPx then index
        else loop(end, usedCells + advance)

    val fitted = loop(from, 0) - from
    if fitted > 0 then fitted else CharWidth.clusterEnd(text, from) - from

  /** [[normalizeCollapsedCarets]] of carets whose first character is at `absoluteStartColumn`. A hidden column's caret
    * is the next visible one's, which is no collapse to spread apart, so only the visible stops are normalised.
    */
  private[layout] def normalizeCollapsedCarets(
    rawXs: IArray[Float],
    resolver: LineFontResolver,
    absoluteStartColumn: Int
  ): IArray[Float] =
    if !resolver.hasHidden then normalizeCollapsedCarets(rawXs)
    else
      val characters = rawXs.length - 1
      val hidden     = resolver.hiddenMask(absoluteStartColumn, characters)
      val visible    = (0 until characters).filterNot(hidden(_))
      val normalised = normalizeCollapsedCarets(IArray.from(visible.map(rawXs(_)) :+ rawXs(characters)))
      val carets     = new Array[Float](rawXs.length)
      carets(characters) = normalised(visible.length)

      @annotation.tailrec
      def fill(index: Int, visibleRank: Int): Unit =
        if index >= 0 then
          if hidden(index) then
            carets(index) = carets(index + 1)
            fill(index - 1, visibleRank)
          else
            carets(index) = normalised(visibleRank - 1)
            fill(index - 1, visibleRank - 1)

      fill(characters - 1, visible.length)
      IArray.unsafeFromArray(carets)

  private val CollapsedCaretEpsilon = 0.01f

  /** Only a pair of neighbouring stops at the same x past the first can be spread, so lines without one are returned as
    * measured instead of being copied.
    */
  private def hasCollapsedStops(rawXs: IArray[Float]): Boolean =
    (1 until rawXs.length - 1).exists(index => math.abs(rawXs(index + 1) - rawXs(index)) <= CollapsedCaretEpsilon)

  private[layout] def normalizeCollapsedCarets(rawXs: IArray[Float]): IArray[Float] =
    if rawXs.length < 3 || !hasCollapsedStops(rawXs) then rawXs
    else
      val normalized = Array.tabulate(rawXs.length)(rawXs(_))

      @annotation.tailrec
      def plateauEndFrom(index: Int, plateauValue: Float): Int =
        if index + 1 < normalized.length && math.abs(normalized(index + 1) - plateauValue) <= CollapsedCaretEpsilon then
          plateauEndFrom(index + 1, plateauValue)
        else index

      @annotation.tailrec
      def normalizeFrom(index: Int): Unit =
        if index < normalized.length - 1 then
          val plateauValue = normalized(index)
          if math.abs(normalized(index + 1) - plateauValue) <= CollapsedCaretEpsilon then
            val plateauEnd = plateauEndFrom(index + 1, plateauValue)

            val plateauStart = index - 1
            val startX       = normalized(plateauStart)
            val endX         = normalized(plateauEnd)
            val segmentCount = plateauEnd - plateauStart

            if endX > startX && segmentCount > 0 then
              val step = (endX - startX) / segmentCount.toFloat
              (plateauStart + 1 to plateauEnd).foreach { pointIndex =>
                normalized(pointIndex) = startX + step * (pointIndex - plateauStart)
              }

            normalizeFrom(plateauEnd + 1)
          else normalizeFrom(index + 1)

      normalizeFrom(1)

      IArray.unsafeFromArray(normalized)
