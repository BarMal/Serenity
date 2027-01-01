package com.serenity.ui.layout

import java.util.concurrent.atomic.AtomicReference

import com.serenity.config.InterfaceDensity
import com.serenity.ui.renderer.FontSpec

/** The one-line rows the interface is made of, sized from the font its text is in rather than from the code font's
  * grid.
  */
final private[serenity] class UiRows(memos: LayoutMemos):
  import UiRows.*

  private val lastBaseline = AtomicReference[Option[Baseline]](None)

  /** From the top of a row `heightPx` tall to the baseline that has the capitals of `font` in the middle of it, or as
    * near as leaves room for what hangs below the line. Without a measurer, a cell grid's `gridAscentPx`.
    */
  def baselinePx(font: FontSpec, heightPx: Int, gridAscentPx: Int): Int =
    lastBaseline.get match
      case Some(known) if known.heightPx == heightPx && known.font == font => known.px
      case _ =>
        memos.measurer.fold(gridAscentPx) { measurer =>
          val px = centred(font, heightPx, measurer)
          lastBaseline.set(Some(Baseline(font, heightPx, px)))
          px
        }

  /** How tall a row of `font` is at `density`: its line of text and the space around it, rounded once. Without a
    * measurer, a cell grid's `gridLinePx`.
    */
  def heightPx(font: FontSpec, density: InterfaceDensity, gridLinePx: Int): Int =
    memos.measurer.fold(gridLinePx)(measurer =>
      math.round(measurer.linePx(font) + 2 * paddingEm(density) * font.sizePt).toInt
    )

  private def centred(font: FontSpec, heightPx: Int, measurer: TextMeasurer): Int =
    val capitals = CapitalHeight.of(font, measurer)
    val hangs    = math.ceil(measurer.inkBounds(font, Descenders).bottom.toDouble).toInt.max(0)
    math.round((heightPx + capitals) / 2).min(heightPx - hangs).max(math.ceil(capitals.toDouble).toInt)

private[serenity] object UiRows:

  private val Descenders = "gjpqy"

  final private case class Baseline(font: FontSpec, heightPx: Int, px: Int)

  /** The space above and below a row's line of text, as a share of the font size: 0, 3 and 6 pixels at 14. */
  private def paddingEm(density: InterfaceDensity): Double =
    density match
      case InterfaceDensity.Compact     => 0.0
      case InterfaceDensity.Comfortable => 3.0 / 14
      case InterfaceDensity.Spacious    => 6.0 / 14
