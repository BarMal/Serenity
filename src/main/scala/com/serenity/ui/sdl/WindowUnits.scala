package com.serenity.ui.sdl

import com.serenity.ui.layout.PixelRect

/** The units SDL gives a window's size, pointer and text area in, against the logical pixels the application lays out
  * in. X11 and Windows count real pixels and only state the scale content should be drawn at; Wayland and macOS count
  * logical ones and have the scale in the framebuffer.
  */
final private[serenity] case class WindowUnits(perLogical: Double):
  import WindowUnits.*

  /** Rounded up, so [[toLogical]] gives the same size back. */
  def toWindow(logical: Int): Int = math.ceil(logical * perLogical - Tolerance).toInt

  def toLogical(units: Int): Int = math.floor(units / perLogical + Tolerance).toInt

  def pointer(coordinate: Float): Int = math.floor(coordinate / perLogical).toInt

  /** The units that cover `rect`. */
  def toWindow(rect: PixelRect): SdlRect =
    val left   = math.floor(rect.xPx * perLogical).toInt
    val top    = math.floor(rect.yPx * perLogical).toInt
    val right  = toWindow(rect.xPx + rect.widthPx)
    val bottom = toWindow(rect.yPx + rect.heightPx)
    SdlRect(left, top, right - left, bottom - top)

private[serenity] object WindowUnits:

  val Logical: WindowUnits = WindowUnits(1.0)

  /** `scale` is the one SDL states for the window or its display. */
  def of(videoDriver: Option[String], scale: Double): WindowUnits =
    if videoDriver.exists(PixelSized) then WindowUnits(scale.max(1.0)) else Logical

  private val PixelSized = Set("x11", "windows")
  private val Tolerance  = 1e-6
