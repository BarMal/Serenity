package com.serenity.ui.layout

import com.serenity.ui.renderer.FontSpec

private[ui] object CapitalHeight:

  private val FallbackShareOfAscent = 0.7f

  /** The height of a capital `H`, read off its ink rather than the font's ascent, which is taller than any letter. A
    * font with no `H` has its ascent's usual share.
    */
  def of(font: FontSpec, measurer: TextMeasurer): Float =
    val outline = -measurer.inkBounds(font, "H").top
    if outline > 0.0f then outline else measurer.cellMetrics(font).ascent * FallbackShareOfAscent
