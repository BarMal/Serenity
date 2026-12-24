package com.serenity.ui.skia

import com.serenity.ui.layout.PixelRect

/** At a scale that is not a whole number a kept band's edge can fall part way through a device pixel, which then holds
  * the band's share of a smoothed edge (a rounded header's, say). Clearing the rest as logical rects would round that
  * pixel into the clear and wipe the share, which nothing draws again; so the clear is cut, in device pixels, around
  * every pixel a kept band reaches. A band filled unsmoothed reaches no pixel it does not wholly own, so keeping the
  * pixels it touches keeps nothing it would not keep anyway.
  *
  * Repainting the kept band instead does not work: the clear leaves its other split pixels holding the old smoothed
  * edge, and the band's edge is then blended over itself a second time.
  */
private[skia] object SplitPixelClear:

  /** The logical rects to fill to clear `uncovered`, and whether they are exactly `uncovered`. At a whole scale they
    * are; at any other they are its device pixels that no rect of `preserved` reaches.
    */
  def areas(
    uncovered: List[PixelRect],
    preserved: List[PixelRect],
    scaleX: Double,
    scaleY: Double
  ): (List[(Double, Double, Double, Double)], Boolean) =
    if isWhole(scaleX) && isWhole(scaleY) then
      (
        uncovered.map(area => (area.xPx.toDouble, area.yPx.toDouble, area.widthPx.toDouble, area.heightPx.toDouble)),
        true
      )
    else
      val kept = preserved.map(device(_, scaleX, scaleY, outward = true))
      val pieces = uncovered
        .flatMap(area => PixelRect.uncoveredWithin(device(area, scaleX, scaleY, outward = false), kept))
        .map(piece =>
          (
            piece.xPx / scaleX,
            piece.yPx / scaleY,
            piece.widthPx / scaleX,
            piece.heightPx / scaleY
          )
        )
      (pieces, false)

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
