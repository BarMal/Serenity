package com.serenity.ui.layout

import com.serenity.richtext.ParagraphAlignment
import com.serenity.state.models.TextVisualLine

/** Shifts a logical line's rows by its paragraph's alignment, within the room each row has left of the offset it
  * already carries (the indent a drop cap reserves).
  */
private[layout] object ParagraphAlignmentLayout:

  def apply(
    lines: Vector[TextVisualLine],
    lineIndex: Int,
    panelWidthPx: Int,
    richText: RichTextContext
  ): Vector[TextVisualLine] =
    val alignment = richText.document
      .flatMap(_.paragraphAt(lineIndex))
      .map(richText.headings.alignmentOf)
      .getOrElse(ParagraphAlignment.Left)

    if alignment == ParagraphAlignment.Left then lines
    else lines.map(line => applyAlignment(line, alignment, panelWidthPx))

  private def applyAlignment(
    line: TextVisualLine,
    alignment: ParagraphAlignment,
    panelWidthPx: Int
  ): TextVisualLine =
    val availablePx = math.max(0.0f, panelWidthPx.toFloat - line.xOffsetPx - line.widthPx)
    val offsetPx =
      alignment match
        case ParagraphAlignment.Left | ParagraphAlignment.Justify => 0.0f
        case ParagraphAlignment.Center                            => availablePx / 2.0f
        case ParagraphAlignment.Right                             => availablePx

    if offsetPx <= 0.0f then line else line.copy(xOffsetPx = line.xOffsetPx + offsetPx)
