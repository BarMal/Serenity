package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

/** How a surface sets the text it puts on its grid of cells, while a scope of [[TextDrawing]] says otherwise. */
final private[skia] class GridTextScope(gridAscentPx: Int):

  private val byFont   = AtomicBoolean(false)
  private val ascentPx = AtomicInteger(gridAscentPx)

  def isSpacedByFont: Boolean = byFont.get()

  /** From the top of a row to the baseline of its text. */
  def ascent: Int = ascentPx.get()

  def spacedByFont(draw: => Unit): Unit =
    val before = byFont.getAndSet(true)
    try draw
    finally byFont.set(before)

  def withAscent(px: Int)(draw: => Unit): Unit =
    val before = ascentPx.getAndSet(px)
    try draw
    finally ascentPx.set(before)
