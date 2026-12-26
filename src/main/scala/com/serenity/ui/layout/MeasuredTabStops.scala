package com.serenity.ui.layout

import com.serenity.ui.layout.TextCaretMeasurement.LineFontResolver

/** Tab stops for measured rows (owner, #2618 comment 8096414696): a tab advances to the next multiple of `tabSize`
  * spaces of the base font, counted from the start of the visual row. Shaping, and every cache keyed by text, keep a
  * tab's own fixed advance; the stops are applied here, to a row's carets once they are summed, so a row's geometry
  * still depends only on its own text.
  */
private[layout] object MeasuredTabStops:

  /** How near a stop a caret must be to count as on it, so float noise in the sums cannot skip a whole stop. */
  private val OnStopPx = 0.01f

  def stopPx(resolver: LineFontResolver, measurer: TextMeasurer): Float =
    resolver.tabSize * measurer.glyphWidthPx(resolver.baseFont, " ")

  /** `carets` and `edges` (one per character boundary of `text`) with every tab taken to its stop and everything after
    * it moved by the same amount. A row without a tab comes back as it was.
    */
  def applied(
    text: String,
    carets: IArray[Float],
    edges: IArray[Float],
    resolver: LineFontResolver,
    measurer: TextMeasurer
  ): (IArray[Float], IArray[Float]) =
    if text.indexOf('\t') < 0 then (carets, edges)
    else
      val shifts      = shiftsOf(text, carets, stopPx(resolver, measurer), resolver.tabOriginPx)
      val movedCarets = IArray.tabulate(carets.length)(index => carets(index) + shifts(index))
      val movedEdges = IArray.tabulate(edges.length) { index =>
        if index > 0 && index <= text.length && text(index - 1) == '\t' then movedCarets(index)
        else edges(index) + shifts(index)
      }
      (movedCarets, movedEdges)

  def appliedToCarets(
    text: String,
    carets: IArray[Float],
    resolver: LineFontResolver,
    measurer: TextMeasurer
  ): IArray[Float] =
    if text.indexOf('\t') < 0 then carets
    else
      val shifts = shiftsOf(text, carets, stopPx(resolver, measurer), resolver.tabOriginPx)
      IArray.tabulate(carets.length)(index => carets(index) + shifts(index))

  /** How far each caret moves: a tab's caret after it lands on the first stop past its caret before it. */
  private def shiftsOf(text: String, carets: IArray[Float], stop: Float, originPx: Float): IArray[Float] =
    if stop <= 0.0f then IArray.fill(carets.length)(0.0f)
    else
      IArray.from((0 until carets.length - 1).scanLeft(0.0f) { (shift, index) =>
        if index < text.length && text(index) == '\t' then
          val before = originPx + carets(index) + shift
          (math.floor((before + OnStopPx) / stop).toFloat + 1.0f) * stop - originPx - carets(index + 1)
        else shift
      })
