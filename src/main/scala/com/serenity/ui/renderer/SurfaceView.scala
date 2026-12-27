package com.serenity.ui.renderer

import com.serenity.ui.layout.{CellMetrics, ViewportSize}

/** What a window tells the application about the surface it shows: its cell metrics, its size in cells, and its pixel
  * geometry. It names no window-system type, so a window that paints without Swing can provide it.
  */
trait SurfaceView:
  def metrics: CellMetrics
  def viewportSize: ViewportSize
  def geometry: SurfaceGeometry

object SurfaceView:

  /** `view` read once, its grid worked out from the same size as its pixels (#3079). A window's canvas takes a new size
    * before the grid for it is published, and on X a late first size moves it back and forth (#3103); a frame that read
    * the two apart could lay out one size and draw at another. A frame takes this once and reads everything from it.
    */
  def sizedOnce(view: SurfaceView): SurfaceView =
    val geometry = view.geometry
    val metrics  = view.metrics
    Sized(metrics, metrics.viewportSize(geometry.logicalWidthPx, geometry.logicalHeightPx), geometry)

  final private case class Sized(metrics: CellMetrics, viewportSize: ViewportSize, geometry: SurfaceGeometry)
      extends SurfaceView
