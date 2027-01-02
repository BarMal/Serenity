package com.serenity.ui.theme

import com.serenity.lsp.config.LanguageId
import com.serenity.ui.color.RenderColor

/** The faces highlighted Markdown source is set in. Layout and the draw path both take them from here, so the glyphs
  * painted are the ones whose advances were measured.
  */
object MarkdownSourceStyling:

  // The highlighter's faces are the same in every theme, which gives it its colours only.
  private val anyTheme = Theme.dark

  /** Whether `line` can hold a construct set in a face of its own: a heading, a list marker, a quotation or code. */
  def mayRestyle(line: String): Boolean =
    line.indexOf('`') >= 0 || {
      val first = line.indexWhere(!_.isWhitespace)
      first >= 0 && ("#>-*+".indexOf(line.charAt(first)) >= 0 || line.charAt(first).isDigit)
    }

  /** Each stretch of the whole logical `line` that is bold or slanted, as `(startColumn, endColumn, style)`. */
  def faces(line: String, headings: HeadingSettings): Vector[(Int, Int, TextStyle)] =
    if !mayRestyle(line) then Vector.empty
    else
      val segments = styled(
        highlighted(line),
        line,
        anyTheme,
        headings
      )
      val ends = segments.scanLeft(0)(_ + _.content.length)
      ends
        .lazyZip(ends.drop(1))
        .lazyZip(segments)
        .collect {
          case (start, end, segment) if start < end && (segment.style.isBold || segment.style.isItalic) =>
            (start, end, segment.style)
        }
        .toVector

  /** `segments`, the highlighted pieces of the whole logical `line`, with a heading's text in the weight, slant,
    * underline and colour the heading settings give its level, and its `#` marker left as the theme has it.
    */
  def styled(segments: List[StyledText], line: String, theme: Theme, headings: HeadingSettings): List[StyledText] =
    headingLevel(line).fold(segments) { level =>
      val heading = headings.textStyle(level)
      segments.map { segment =>
        if segment.content.forall(char => char == '#' || char.isWhitespace) then segment
        else
          segment.copy(
            style = segment.style.copy(
              isBold = heading.isBold,
              isItalic = segment.style.isItalic || heading.isItalic,
              isUnderlined = segment.style.isUnderlined || heading.isUnderlined
            ),
            foregroundColor = headingForeground(segment.foregroundColor, level, theme, headings)
          )
      }
    }

  /** The colour a level-`level` Markdown heading's text is painted in, given the colour `painted` the highlighter gave
    * it. Only the theme's heading colour is replaced, not a link's or a code span's inside the heading.
    */
  def headingForeground(painted: RenderColor, level: Int, theme: Theme, headings: HeadingSettings): RenderColor =
    if painted == theme.colorFor(SyntaxElement.Heading).foreground then
      headings.colourFor(level, markdown = true).resolve(theme)
    else painted

  private[ui] def headingLevel(line: String): Option[Int] =
    val hashes = line.takeWhile(_ == '#').length
    Option.when(hashes >= 1 && hashes <= 6 && line.length > hashes && line.charAt(hashes).isWhitespace)(hashes)

  /** Whether an edit that made `after` of `before`, the first `kept` characters and the last `keptAfter` of which it
    * left alone, changed how any of those are highlighted: a heading made or unmade, a code span closed far from where
    * it opened.
    */
  def restylesAround(before: String, after: String, kept: Int, keptAfter: Int): Boolean =
    (mayRestyle(before) || mayRestyle(after)) && {
      val was = highlighted(before)
      val now = highlighted(after)
      looks(slice(was, 0, kept)) != looks(slice(now, 0, kept)) ||
      looks(slice(was, before.length - keptAfter, before.length)) !=
        looks(slice(now, after.length - keptAfter, after.length))
    }

  private def highlighted(line: String): List[StyledText] =
    ThemeManager.computeHighlightLine(line, anyTheme, Some(LanguageId.Markdown), None)

  /** `segments` without their text: how many characters each look runs for. */
  private def looks(segments: List[StyledText]): List[(StyledText, Int)] =
    segments.foldLeft(List.empty[(StyledText, Int)]) { (acc, segment) =>
      val look = segment.copy(content = "")
      acc match
        case (previous, length) :: rest if previous == look => (previous, length + segment.content.length) :: rest
        case _                                              => (look, segment.content.length) :: acc
    }

  /** The pieces of `segments` within `[startColumn, endColumn)` of the line they make up. */
  def slice(segments: List[StyledText], startColumn: Int, endColumn: Int): List[StyledText] =
    val starts = segments.scanLeft(0)(_ + _.content.length)
    segments.lazyZip(starts).toList.flatMap { (segment, start) =>
      val from  = math.max(startColumn - start, 0)
      val until = math.min(endColumn - start, segment.content.length)
      Option.when(from < until)(segment.copy(content = segment.content.substring(from, until)))
    }
