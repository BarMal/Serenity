package com.serenity.ui.layout

import scala.annotation.tailrec

import com.serenity.text.PrimitiveArrays
import com.serenity.text.fallback.{FallbackRun, FontSlot}
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.layout.TextCaretMeasurement.{ColumnFontRun, LineFontResolver}
import com.serenity.ui.renderer.FontSpec

/** Cuts a line's [[LineFontResolver]] where its own fonts have no glyph, so the missing glyphs are measured, and by the
  * same runs painted, in the fallback fonts: fallback becomes more [[ColumnFontRun]]s, each in the font its column
  * already had, with the fallback family swapped in.
  */
private[layout] object FallbackResolution:

  /** `resolver` with fallback runs for `text`, whose first character is at `firstColumn`. A line the primary font
    * covers throughout returns `resolver` itself, so it keeps its identity and its cache entries.
    */
  def apply(
    resolver: LineFontResolver,
    itemised: Vector[FallbackRun],
    firstColumn: Int,
    fallback: FontFallback
  ): LineFontResolver =
    if itemised.forall(_.slot == FontSlot.Primary) then resolver
    else resolver.copy(runs = cut(resolver, itemised, firstColumn, fallback), fallbackFamilies = fallback.slotFamilies)

  /** `itemised` is in order, so it is walked once alongside the cuts: a line with an emoji in every word has as many of
    * the one as of the other.
    */
  private def cut(
    resolver: LineFontResolver,
    itemised: Vector[FallbackRun],
    firstColumn: Int,
    fallback: FontFallback
  ): Vector[ColumnFontRun] =
    val cuts     = cutsOf(resolver, itemised, firstColumn)
    val baseSlot = Vector.tabulate(fallback.slotCount)(slot => fallback.specFor(FontSlot(slot), resolver.baseFont))
    val runs     = Vector.newBuilder[ColumnFontRun]

    def drawnIn(slot: FontSlot, styled: FontSpec): FontSpec =
      if (styled eq resolver.baseFont) && slot.index < baseSlot.length then baseSlot(slot.index)
      else fallback.specFor(slot, styled)

    @tailrec
    def from(cut: Int, item: Int): Unit =
      if cut + 1 < cuts.length then
        val start = cuts(cut)
        val end   = cuts(cut + 1)
        if item < itemised.length && firstColumn + itemised(item).until <= start then from(cut, item + 1)
        else
          val slot =
            if item < itemised.length && firstColumn + itemised(item).from <= start then itemised(item).slot
            else FontSlot.Primary
          val own = resolver.runIndexAt(start)
          if slot != FontSlot.Primary then
            val styled = if own < 0 then resolver.baseFont else resolver.runs(own).font
            val hidden = own >= 0 && resolver.runs(own).hidden
            runs += ColumnFontRun(start, end, drawnIn(slot, styled), hidden, slot)
          else if own >= 0 then runs += resolver.runs(own).copy(startColumn = start, endColumn = end)
          from(cut + 1, item)
    from(0, 0)
    runs.result()

  private def cutsOf(resolver: LineFontResolver, itemised: Vector[FallbackRun], firstColumn: Int): IArray[Int] =
    val own   = FontRunEdges.of(resolver.runs)
    val edges = java.util.Arrays.copyOf(own, own.length + 2 * itemised.count(_.slot != FontSlot.Primary))
    @tailrec
    def fill(item: Int, at: Int): Unit =
      if item < itemised.length then
        val run = itemised(item)
        if run.slot == FontSlot.Primary then fill(item + 1, at)
        else
          edges(at) = firstColumn + run.from
          edges(at + 1) = firstColumn + run.until
          fill(item + 1, at + 2)
    fill(0, own.length)
    PrimitiveArrays.sortedDistinct(edges)
