package com.serenity.ui.skia

import com.serenity.ui.renderer.{DeviceArea, FrameImage}

/** [[PixelMove]] for the pooled image, so it can follow a scrolled surface without a copy out of Skia. */
private[skia] object ImageMove:

  /** `area` of `image` moved down by `dyPx` rows (up if negative), as [[PixelMove.inPlace]] moves a surface's: rows
    * that would land outside the image are dropped, and nothing outside the destination changes. Rows are copied from
    * the first to the last when moving up and from the last to the first when moving down, so no row is read after it
    * was overwritten.
    */
  def apply(image: FrameImage, area: DeviceArea, dyPx: Int): Unit =
    val width = image.widthPx
    val left  = area.left.max(0)
    val right = (area.left + area.width).min(width)
    val first = area.top.max(0).max(-dyPx)
    val last  = (area.top + area.height).min(image.heightPx).min(image.heightPx - dyPx)
    if dyPx != 0 && left < right && first < last then
      val rows = if dyPx < 0 then first until last else (first until last).reverse
      rows.foreach(row =>
        System.arraycopy(image.argb, row * width + left, image.argb, (row + dyPx) * width + left, right - left)
      )
