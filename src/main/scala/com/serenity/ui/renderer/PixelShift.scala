package com.serenity.ui.renderer

import java.lang.Double.{doubleToRawLongBits, longBitsToDouble}
import java.util.concurrent.atomic.AtomicLong

/** The pixel translation a surface is drawing under, kept as two raw doubles so that entering and leaving one asks
  * nothing of the heap: a list row draws each of its lines under a translation of its own.
  *
  * The two halves are not updated together. That holds because a surface is drawn by one thread per frame (the render
  * pool's contract), so nothing reads one half while the other is changing.
  */
final private[ui] class PixelShift:
  private val x = AtomicLong(doubleToRawLongBits(0.0))
  private val y = AtomicLong(doubleToRawLongBits(0.0))

  def xPx: Double = longBitsToDouble(x.get())

  def yPx: Double = longBitsToDouble(y.get())

  def isZero: Boolean = xPx == 0.0 && yPx == 0.0

  def left(edge: Int): Int   = if isZero then edge else math.floor(edge + xPx).toInt
  def top(edge: Int): Int    = if isZero then edge else math.floor(edge + yPx).toInt
  def right(edge: Int): Int  = if isZero then edge else math.ceil(edge + xPx).toInt
  def bottom(edge: Int): Int = if isZero then edge else math.ceil(edge + yPx).toInt

  // Inline, render too, so entering a translation builds no closure for what is drawn under it.
  inline def by(dxPx: Double, dyPx: Double)(inline render: => Unit): Unit =
    val outerX = x.get()
    val outerY = y.get()
    x.set(doubleToRawLongBits(longBitsToDouble(outerX) + dxPx))
    y.set(doubleToRawLongBits(longBitsToDouble(outerY) + dyPx))
    try render
    finally
      x.set(outerX)
      y.set(outerY)
