package com.serenity.ui.renderer

import com.serenity.ui.layout.{CellMetrics, ViewportSize}

/** What a window tells the application about the surface it shows: its cell metrics, its size in cells, and its pixel
  * geometry. It names no window-system type, so a window that paints without Swing can provide it.
  */
trait SurfaceView:
  def metrics: CellMetrics
  def viewportSize: ViewportSize
  def geometry: SurfaceGeometry
