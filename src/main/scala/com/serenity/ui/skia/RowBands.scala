package com.serenity.ui.skia

import com.serenity.ui.renderer.DeviceArea

/** One area per run of rows some areas overlap or touch in, spanning all of them across, top first. A frame records
  * hundreds of painted rectangles, and an exact plan over them cost more than the copy it saved (#2489); copying more
  * of the surface a frame came from is always correct, since that surface is what was shown.
  */
final private[skia] case class RowBands private (areas: List[DeviceArea]):

  /** Bands never overlap or touch, so the ones `area` joins are a run, and spanning them with it leaves that true. */
  def add(area: DeviceArea): RowBands =
    if area.isEmpty then this
    else
      val (above, rest)   = areas.span(band => bottom(band) < area.top)
      val (joined, below) = rest.span(band => band.top <= bottom(area))
      RowBands(above ++ (joined.foldLeft(area)(RowBands.spanning) :: below))

  private def bottom(area: DeviceArea): Int = area.top + area.height

object RowBands:
  val empty: RowBands = RowBands(Nil)

  def of(areas: List[DeviceArea]): RowBands =
    RowBands(
      areas
        .filterNot(_.isEmpty)
        .sortBy(_.top)
        .foldLeft(List.empty[DeviceArea]) {
          case (band :: done, next) if next.top <= band.top + band.height => spanning(band, next) :: done
          case (done, next)                                               => next :: done
        }
        .reverse
    )

  private def spanning(a: DeviceArea, b: DeviceArea): DeviceArea =
    val left   = a.left.min(b.left)
    val top    = a.top.min(b.top)
    val right  = (a.left + a.width).max(b.left + b.width)
    val bottom = (a.top + a.height).max(b.top + b.height)
    DeviceArea(left, top, right - left, bottom - top)
