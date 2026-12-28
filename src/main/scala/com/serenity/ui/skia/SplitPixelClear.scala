package com.serenity.ui.skia

import com.serenity.ui.layout.PixelRect

/** At a scale that is not a whole number a kept band's edge can fall part way through a device pixel, which then holds
  * the band's share of a smoothed edge (a rounded header's, say). Clearing the rest as logical rects would round that
  * pixel into the clear and wipe the share, which nothing draws again; so the clear is cut, in device pixels, around
  * every pixel a kept band reaches. A band filled unsmoothed reaches no pixel it does not wholly own, so keeping the
  * pixels it touches keeps nothing it would not keep anyway.
  *
  * A kept row of text is not smoothed at its edges, and its ink past them is painted again beside whatever is cleared,
  * so it gives such a pixel up: a pixel both kept and painted on again would hold its ink twice.
  *
  * Repainting the kept band instead does not work: the clear leaves its other split pixels holding the old smoothed
  * edge, and the band's edge is then blended over itself a second time.
  */
private[skia] object SplitPixelClear:

  /** The logical rects to fill to clear `uncovered`, and the logical pixels of it that fill leaves partly as they were.
    * At a whole scale they are `uncovered` itself and none; at any other, its device pixels that no rect of `smoothed`
    * reaches, and those one does.
    */
  def areas(
    uncovered: List[PixelRect],
    smoothed: => List[PixelRect],
    scaleX: Double,
    scaleY: Double
  ): (List[(Double, Double, Double, Double)], List[PixelRect]) =
    if isWhole(scaleX) && isWhole(scaleY) then
      (
        uncovered.map(area => (area.xPx.toDouble, area.yPx.toDouble, area.widthPx.toDouble, area.heightPx.toDouble)),
        Nil
      )
    else
      val kept  = smoothed.map(device(_, scaleX, scaleY, outward = true))
      val areas = uncovered.map(device(_, scaleX, scaleY, outward = false))
      val pieces = areas
        .flatMap(PixelRect.uncoveredWithin(_, kept))
        .map(piece =>
          (
            piece.xPx / scaleX,
            piece.yPx / scaleY,
            piece.widthPx / scaleX,
            piece.heightPx / scaleY
          )
        )
      val split = areas.flatMap(area => kept.flatMap(area.intersection)).map(logical(_, scaleX, scaleY))
      (pieces, split)

  /** Every logical pixel that `area`, in device pixels, reaches. */
  private def logical(area: PixelRect, scaleX: Double, scaleY: Double): PixelRect =
    val (left, top)     = (math.floor(area.xPx / scaleX).toInt, math.floor(area.yPx / scaleY).toInt)
    val (right, bottom) = (math.ceil(area.rightPx / scaleX).toInt, math.ceil(area.bottomPx / scaleY).toInt)
    PixelRect(left, top, right - left, bottom - top)

  private def isWhole(scale: Double): Boolean = math.abs(scale - math.rint(scale)) < 1e-6

  /** `area` in device pixels: every pixel it reaches when `outward`, else the pixels an unsmoothed fill of it covers,
    * its edges rounded to the nearest pixel and a half rounded up.
    */
  private def device(area: PixelRect, scaleX: Double, scaleY: Double, outward: Boolean): PixelRect =
    def edge(logicalPx: Int, scale: Double, far: Boolean): Int =
      val at = logicalPx * scale
      if !outward then math.floor(at + 0.5).toInt
      else if far then math.ceil(at - 1e-6).toInt
      else math.floor(at + 1e-6).toInt
    val left   = edge(area.xPx, scaleX, far = false)
    val top    = edge(area.yPx, scaleY, far = false)
    val right  = edge(area.rightPx, scaleX, far = true)
    val bottom = edge(area.bottomPx, scaleY, far = true)
    PixelRect(left, top, right - left, bottom - top)
