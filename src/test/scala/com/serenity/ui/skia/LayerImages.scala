package com.serenity.ui.skia

import org.jetbrains.skia.{Image, Surface}

/** Looks at a published frame as the one picture the layer draws from its bands. */
private[serenity] object LayerImages:

  def widthPx(frame: LayerImage): Int = frame.bands.map(_.image.getWidth).max

  def heightPx(frame: LayerImage): Int = frame.bands.map(band => band.topPx + band.image.getHeight).max

  def joined(frame: LayerImage): Image =
    val surface = Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx(frame), heightPx(frame)))
    try
      frame.draw(surface.getCanvas)
      surface.makeImageSnapshot()
    finally surface.close()
