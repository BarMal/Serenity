package com.serenity.ui.renderer

/** The device pixels of a frame, or of something laid over one: `argb` holds them row by row from the top, a
  * premultiplied ARGB int each. An `opaque` image's alpha bits mean nothing. Whoever holds the image may write its
  * pixels, and a window shows them without a copy.
  */
final class FrameImage private (val widthPx: Int, val heightPx: Int, val opaque: Boolean, val argb: Array[Int]):

  /** The same pixels, shown without blending. */
  def asOpaque: FrameImage = if opaque then this else new FrameImage(widthPx, heightPx, opaque = true, argb)

object FrameImage:

  def apply(widthPx: Int, heightPx: Int, opaque: Boolean): FrameImage =
    new FrameImage(widthPx, heightPx, opaque, new Array[Int](widthPx * heightPx))
