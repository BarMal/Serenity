package com.serenity.ui.skia

import org.jetbrains.skia.{Image, Surface}

/** Looks at a published frame as the one picture the layer draws from its bands. */
private[serenity] object LayerImages:

  def widthPx(frame: LayerImage): Int = frame.tiles.map(tile => tile.area.left + tile.area.width).max

  def heightPx(frame: LayerImage): Int = frame.tiles.map(tile => tile.area.top + tile.area.height).max

  def joined(frame: LayerImage): Image =
    val surface = Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx(frame), heightPx(frame)))
    try
      frame.draw(surface.getCanvas)
      surface.makeImageSnapshot()
    finally surface.close()
