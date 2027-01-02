package com.serenity.ui.renderer

import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.SemanticToken
import com.serenity.richtext.ParagraphRole
import com.serenity.state.models.{AppState, Buffer, TextVisualLine}
import com.serenity.state.reducers.CompositionPreview
import com.serenity.ui.layout.TextLayoutSnapshot
import com.serenity.ui.theme.{
  MarkdownInlineStyling,
  MarkdownSourceStyling,
  RichTextStyling,
  StyledText,
  TextStyle,
  Theme
}

/** The styled segments one visual line is painted with when its styling is not simply the syntax highlighter's: rich
  * text runs, text outside the focused body dimmed, and inline Markdown restyled with its markers hidden. `None` leaves
  * the line to the highlighter.
  */
private[renderer] object RendererLineSegments:

  def forLine(
    visualLine: TextVisualLine,
    theme: Theme,
    snapshot: TextLayoutSnapshot,
    activeBodyLine: Int => Boolean,
    buffer: Buffer,
    state: AppState,
    context: RenderContext,
    semanticTokens: Option[List[SemanticToken]]
  ): Option[List[StyledText]] =
    val segments = ordinarySegments(visualLine, theme, snapshot, activeBodyLine, buffer, state, context, semanticTokens)
    CompositionPreview.spanOf(state, buffer).filter(_.line == visualLine.bufferLine) match
      case Some(span) =>
        val base = segments.getOrElse(highlighted(visualLine, theme, buffer, state, context, semanticTokens))
        Some(CompositionStyling.overlay(base, visualLine, span, theme))
      case None => segments

  private def ordinarySegments(
    visualLine: TextVisualLine,
    theme: Theme,
    snapshot: TextLayoutSnapshot,
    activeBodyLine: Int => Boolean,
    buffer: Buffer,
    state: AppState,
    context: RenderContext,
    semanticTokens: Option[List[SemanticToken]]
  ): Option[List[StyledText]] =
    val base = focusDimmed(visualLine, theme, snapshot, activeBodyLine)
    val view = snapshot.markdownInline
    if !view.isActive then
      markdownSource(visualLine, theme, snapshot, activeBodyLine, buffer, state, context).orElse(base)
    else
      // The whole logical line is scanned, since a wrapped row can sit inside an emphasis that opened on an earlier one.
      val line = buffer.document.content.getLine(visualLine.bufferLine).getOrElse("")
      val runs = view.runsOn(visualLine.bufferLine, line)
      if runs.isEmpty then base
      else
        // A dimmed heading is restyled in its own colours first, which the dimming then keeps; its hidden markers are
        // painted in the background and stay hidden.
        val dimmedHeading = !activeBodyLine(visualLine.bufferLine) && MarkdownSourceStyling.headingLevel(line).isDefined
        val segments =
          if dimmedHeading then highlighted(visualLine, theme, buffer, state, context, semanticTokens)
          else base.getOrElse(highlighted(visualLine, theme, buffer, state, context, semanticTokens))
        val restyled = MarkdownInlineStyling.restyle(
          segments,
          runs,
          visualLine.startColumn,
          view.hidesMarkersOn(visualLine.bufferLine),
          theme,
          view.baseIsMonospaced,
          context.fontForBuffer(buffer).sizePt,
          snapshot.headings,
          // A table row placed by its stops keeps every column, hidden or not, so the painter can find each one's
          // glyph and style by its column.
          onCells = !snapshot.usesMeasuredLayout && !visualLine.row.placedByStops
        )
        Some(
          if !dimmedHeading then restyled
          else
            restyled.map(segment =>
              if segment.foregroundColor == theme.background then segment else dimmedHeadingSegment(segment, theme)
            )
        )

  /** A row of highlighted Markdown source, cut from its whole logical line: the rows a heading, a quotation or a code
    * span wraps onto are part of it. A row that is not focused keeps its faces, which are what it was measured in, and
    * loses its colours.
    */
  private def markdownSource(
    visualLine: TextVisualLine,
    theme: Theme,
    snapshot: TextLayoutSnapshot,
    activeBodyLine: Int => Boolean,
    buffer: Buffer,
    state: AppState,
    context: RenderContext
  ): Option[List[StyledText]] =
    Option
      .when(
        state.syntaxHighlightingEnabled && snapshot.richTextDocument.isEmpty &&
          buffer.document.language.contains(LanguageId.Markdown)
      )(buffer.document.content.getLine(visualLine.bufferLine).getOrElse(""))
      .filter(MarkdownSourceStyling.mayRestyle)
      .map { line =>
        val whole = context.caches.themeHighlightCache.highlightLine(line, theme, buffer.document.language, None)
        val row = MarkdownSourceStyling.slice(
          MarkdownSourceStyling.styled(whole, line, theme, snapshot.headings),
          visualLine.startColumn,
          visualLine.endColumn
        )
        if activeBodyLine(visualLine.bufferLine) then row
        else if MarkdownSourceStyling.headingLevel(line).isDefined then row.map(dimmedHeadingSegment(_, theme))
        else row.map(muted(_, theme))
      }

  private def highlighted(
    visualLine: TextVisualLine,
    theme: Theme,
    buffer: Buffer,
    state: AppState,
    context: RenderContext,
    semanticTokens: Option[List[SemanticToken]]
  ): List[StyledText] =
    if state.syntaxHighlightingEnabled then
      context.caches.themeHighlightCache.highlightLine(visualLine.text, theme, buffer.document.language, semanticTokens)
    else List(StyledText(visualLine.text, TextStyle.normal, theme.foreground, theme.background))

  private[renderer] def richTextStyledSegments(
    visualLine: TextVisualLine,
    theme: Theme,
    snapshot: TextLayoutSnapshot
  ): Option[List[StyledText]] =
    snapshot.richTextDocument
      .map { document =>
        RichTextStyling.styledLine(
          document,
          visualLine.bufferLine,
          visualLine.startColumn,
          visualLine.endColumn,
          theme,
          snapshot.proseScale,
          snapshot.headings,
          snapshot.roles
        )
      }
      .filter(segments => StyledText.spell(segments, visualLine.text))

  private def focusDimmed(
    visualLine: TextVisualLine,
    theme: Theme,
    snapshot: TextLayoutSnapshot,
    activeBodyLine: Int => Boolean
  ): Option[List[StyledText]] =
    val richSegments = richTextStyledSegments(visualLine, theme, snapshot)
    if activeBodyLine(visualLine.bufferLine) then richSegments
    else
      val baseSegments =
        richSegments.getOrElse(List(StyledText(visualLine.text, TextStyle.normal, theme.foreground, theme.background)))
      val heading = snapshot.richTextDocument
        .flatMap(_.paragraphAt(visualLine.bufferLine))
        .exists(_.role match
          case ParagraphRole.Heading(_) => true
          case _                        => false)
      Some(baseSegments.map(if heading then dimmedHeadingSegment(_, theme) else muted(_, theme)))

  private def muted(segment: StyledText, theme: Theme): StyledText =
    segment.copy(foregroundColor = theme.muted, backgroundColor = theme.background)

  /** How far a dimmed heading's own colour moves toward the muted colour. */
  private val HeadingDimming = 0.5

  /** A heading outside the focused body keeps its colour, dimmed, so a coloured heading stays recognisable; text in the
    * plain text colour has no colour of its own to keep and dims as body text does.
    */
  private def dimmedHeadingSegment(segment: StyledText, theme: Theme): StyledText =
    if segment.foregroundColor == theme.foreground then muted(segment, theme)
    else
      segment.copy(
        foregroundColor = segment.foregroundColor.blendToward(theme.muted, HeadingDimming),
        backgroundColor = theme.background
      )
