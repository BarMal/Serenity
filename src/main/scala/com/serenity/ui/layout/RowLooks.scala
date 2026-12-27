package com.serenity.ui.layout

import com.serenity.state.models.TextVisualLine

/** Whether a row in one frame draws the pixels a row in another drew in the same band: the same buffer line, placed and
  * spaced the same, with a [[com.serenity.state.models.MeasuredRow]] that draws alike. Where along its line each sits
  * does not count, so the rows a key typed earlier in their paragraph moves along keep what they drew. Glyphs a
  * ligature, kerning pair or right-to-left run moves change the row's caret positions, so a row they touch differs. One
  * rule for [[DirtyLineDiff]] and for the ink a kept row is credited with.
  */
object RowLooks:

  def same(previous: TextVisualLine, current: TextVisualLine): Boolean =
    (previous eq current) || (previous.bufferLine == current.bufferLine && previous.xOffsetPx == current.xOffsetPx &&
      previous.spaceBeforePx == current.spaceBeforePx && previous.spaceAfterPx == current.spaceAfterPx &&
      previous.row.drawsLike(current.row))
