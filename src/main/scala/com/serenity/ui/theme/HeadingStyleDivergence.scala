package com.serenity.ui.theme

import java.util.Locale

import com.serenity.richtext.{HeadingProperty, HeadingReformat, InlineMark, ParagraphAlignment}
import com.serenity.ui.theme.config.ColorParser

/** Whether a heading's own value of a property shows otherwise than its level's style would set it: the headings a
  * style change visibly does not reach.
  */
object HeadingStyleDivergence:

  /** Sizes closer than this are the same size. */
  private val SizeTolerancePt = 0.01f

  def differs(
    own: HeadingReformat.OwnValues,
    level: Int,
    property: HeadingProperty,
    settings: HeadingSettings,
    theme: Theme,
    bodyFamily: String
  ): Boolean =
    val style = settings.textStyle(level)
    property match
      case HeadingProperty.Colour =>
        own.colour
          .flatMap(hex => ColorParser.parseColor(hex).toOption)
          .exists(_ != settings.colourFor(level, markdown = false).resolve(theme))
      case HeadingProperty.Size =>
        own.fontSize.exists(size => style.fontSize.forall(styled => math.abs(size - styled) > SizeTolerancePt))
      case HeadingProperty.Family =>
        own.fontFamily.exists(family => lower(family) != lower(style.fontFamily.getOrElse(bodyFamily)))
      case HeadingProperty.Bold      => own.marks.contains(InlineMark.Bold) && !style.isBold
      case HeadingProperty.Italic    => own.marks.contains(InlineMark.Italic) && !style.isItalic
      case HeadingProperty.Underline => own.marks.contains(InlineMark.Underline) && !style.isUnderlined
      case HeadingProperty.Alignment =>
        own.alignment.exists(_ != settings.alignment(level).getOrElse(ParagraphAlignment.Left))

  private def lower(text: String): String = text.trim.toLowerCase(Locale.ROOT)
