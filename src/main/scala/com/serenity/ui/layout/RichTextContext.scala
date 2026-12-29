package com.serenity.ui.layout

import com.serenity.config.MarkdownViewMode
import com.serenity.lsp.config.LanguageId
import com.serenity.markdown.{MarkdownBlockSpans, MarkdownInlineView, MarkerMode}
import com.serenity.richtext.{ParagraphRole, RichTextDocument}
import com.serenity.state.models.{Buffer, Cursor, IndentationSettings}
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.openings.{
  ChapterOpenings,
  LetterShape,
  OpeningContext,
  OpeningSettings,
  ParagraphRoles,
  VirtualDropCaps
}
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.{HeadingSettings, MarkdownSourceStyling, RichTextStyling, TextStyle}

/** The inputs a logical line's wrap depends on besides its text: the rich-text paragraph styles that choose each run's
  * font and a drop cap's role, the prose zoom that scales them, whether drop caps are enabled at all, the chapter
  * openings that are set as drop caps, and how the line's inline Markdown is restyled. `tabSize` is the width a tab
  * takes on the cell grid, `headings` the look its heading paragraphs resolve to and `dropCapGapEm` the room beside a
  * drop cap's glyph, and `fallback` the fonts that draw what the line's own font has no glyph for.
  */
final case class RichTextContext(
    document: Option[RichTextDocument],
    proseScale: Float,
    dropCapsEnabled: Boolean,
    markdown: MarkdownInlineView = MarkdownInlineView.Off,
    tabSize: Int = IndentationSettings.DefaultTabSize,
    headings: HeadingSettings = HeadingSettings.default,
    virtualDropCaps: Option[VirtualDropCaps] = None,
    dropCapGapEm: Float = DropCapLayout.DefaultGapEm,
    resolver: ChapterOpenings.Resolver = ChapterOpenings.standard,
    fallback: FontFallback = FontFallback.Default,
    // Highlighted Markdown source, whose headings, markers, quotes and code are set in faces of their own.
    highlightedSource: Boolean = false
):

  val roles: ParagraphRoles = ParagraphRoles(OpeningContext(dropCapsEnabled, virtualDropCaps), resolver)

  /** The role `line`'s paragraph lays out with; body text where there is no rich document. */
  def layoutRole(line: Int): ParagraphRole =
    document.fold(ParagraphRole.Body)(roles.layoutRole(_, line))

  /** How `line`'s paragraph sets its first letter, when its role is a drop cap's. */
  def letterShape(line: Int): LetterShape =
    document.fold[LetterShape](LetterShape.Drop)(roles.shapeAt(_, line))

  /** The faces `text`, a whole logical line, is set in where they are not the buffer's own. */
  def sourceFaces(text: String): Vector[(Int, Int, TextStyle)] =
    if highlightedSource then MarkdownSourceStyling.faces(text, headings) else Vector.empty

  /** Whether `text` may be set in faces other than the buffer's own, whose advances and heights it then takes. */
  def mayRestyleSource(text: String): Boolean = highlightedSource && MarkdownSourceStyling.mayRestyle(text)

  /** Hiding a marker means measuring glyph by glyph, which a font laid out on the cell grid is not. */
  def requiresMeasuredLayout: Boolean = markdown.isActive

object RichTextContext:

  /** A buffer with no rich-text styling: every line wraps in the one base font. */
  val plain: RichTextContext = RichTextContext(None, 1.0f, dropCapsEnabled = true)

  /** Whether `buffer` is painted as highlighted Markdown source: not as rich text, nor as a preview of it. */
  def isHighlightedSource(
    buffer: Buffer,
    document: Option[RichTextDocument],
    markdown: MarkdownInlineView,
    headings: HeadingSettings
  ): Boolean =
    headings.highlightsSource && document.isEmpty && !markdown.isActive &&
      buffer.document.language.contains(LanguageId.Markdown)

  /** The context the renderer paints `buffer` with at `font`, so row counts can follow the painted wrap. A document
    * that no longer has the buffer's text shape is stale and ignored, exactly as the painted layout ignores it.
    */
  def forBuffer(
    buffer: Buffer,
    font: FontSpec,
    dropCapsEnabled: Boolean,
    markdownViewMode: MarkdownViewMode = MarkdownViewMode.Source,
    cellGrid: Boolean = false,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached,
    tabSize: Int = IndentationSettings.DefaultTabSize,
    headings: HeadingSettings = HeadingSettings.default,
    openings: OpeningSettings = OpeningSettings.default,
    dropCapGapEm: Float = DropCapLayout.DefaultGapEm,
    fallback: FontFallback = FontFallback.Default,
    markdownLiveOnCells: Boolean = false
  ): RichTextContext =
    val content  = buffer.document.content
    val document = buffer.richText.richTextDocument.filter(_.matchesPlainTextShape(content.lineCount, content.weight))
    val markdown = markdownViewFor(buffer, markdownViewMode, cellGrid, wrapCache, font, tabSize, markdownLiveOnCells)
    RichTextContext(
      document,
      RichTextStyling.proseZoom(font.sizePt),
      dropCapsEnabled,
      markdown,
      tabSize,
      headings,
      document.flatMap(wrapCache.virtualDropCaps(_, openings)),
      dropCapGapEm,
      fallback = fallback,
      highlightedSource = isHighlightedSource(buffer, document, markdown, headings)
    )

  /** The x of each pipe of read-mode table row `header` fitted to `paneCells`, as the rows of the table are laid out on
    * a cell grid, or none when `table` has no measured columns.
    */
  def cellTablePipeXs(view: MarkdownInlineView, table: Range.Inclusive, header: String, paneCells: Int): Vector[Int] =
    view.tableColumns
      .of(table)
      .fold(Vector.empty[Int])(columns => TableRowWrap.pipeXs(header, columns.widthsPx.map(math.round), paneCells))

  /** How `buffer`'s inline Markdown is restyled under `viewMode`. A buffer carrying a rich-text document styles its own
    * runs, so it is never restyled twice.
    */
  def markdownViewFor(
    buffer: Buffer,
    viewMode: MarkdownViewMode,
    cellGrid: Boolean,
    wrapCache: WrappedLineCache,
    font: FontSpec,
    tabSize: Int = IndentationSettings.DefaultTabSize,
    liveOnCells: Boolean = false
  ): MarkdownInlineView =
    val mode = MarkerMode.of(
      viewMode,
      buffer.document.language,
      cellGrid || wrapCache.layoutMemos.measurer.isEmpty,
      liveOnCells
    )
    if mode == MarkerMode.Off || buffer.richText.richTextDocument.isDefined then MarkdownInlineView.Off
    else
      val content = buffer.document.content
      val fences = wrapCache.fenceIndex(
        buffer.id,
        content,
        Some(ContentRevision(buffer.document.contentVersion, buffer.document.changesSince))
      )
      val mono = wrapCache.layoutMemos.isMonospaced(font)
      val columns = wrapCache.layoutMemos
        .measuring(measured = !cellGrid)
        .fold(
          wrapCache.tableColumns(buffer.id, content, font)(MarkdownTableMetrics.cellColumnsFor(content, font, tabSize))
        )(measuring =>
          wrapCache.tableColumns(buffer.id, content, font)(
            MarkdownTableMetrics.columnsFor(content, font, mono, measuring)
          )
        )
      MarkdownInlineView(
        mode,
        if mode == MarkerMode.Live then revealedLines(buffer) else Vector.empty,
        fences,
        mono,
        columns
      )

  /** The lines the caret or a selection touches. A caret on a line with nothing to reveal changes no layout, so it is
    * left out and moving between such lines leaves the view, and everything cached under it, as it was.
    */
  private[serenity] def revealedLines(buffer: Buffer): Vector[Range.Inclusive] =
    buffer.editing.cursors.toList.toVector.map(touchedLines).filter { lines =>
      lines.start != lines.end || buffer.document.content
        .getLine(lines.start)
        .exists(MarkdownBlockSpans.mayContainMarkup)
    }

  private def touchedLines(cursor: Cursor): Range.Inclusive =
    val anchorLine = cursor.selectionAnchor.getOrElse(cursor.position).line
    math.min(cursor.position.line, anchorLine) to math.max(cursor.position.line, anchorLine)
