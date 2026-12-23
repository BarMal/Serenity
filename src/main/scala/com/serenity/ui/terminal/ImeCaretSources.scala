package com.serenity.ui.terminal

import java.awt.Rectangle
import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.layout.{FrameGeometry, PixelRect}

/** The carets the window has been told about, freshest-first, for the input method's candidate window: a focused
  * field's own caret, then the caret in the last published frame geometry, then the last caret painted.
  */
final private[terminal] class ImeCaretSources:
  private val fieldCaret    = new AtomicReference[Option[PixelRect]](None)
  private val frameGeometry = new AtomicReference[Option[FrameGeometry]](None)
  // Kept through the caret's blink-off phases, so the candidate window has somewhere to be.
  private val paintedCaret = new AtomicReference[Option[Rectangle]](None)

  def onFieldCaret(caret: Option[PixelRect]): Unit = fieldCaret.set(caret)

  def onFrameGeometry(geometry: FrameGeometry): Unit = frameGeometry.set(Some(geometry))

  def onPaintedCaret(caret: PixelRect): Unit = paintedCaret.set(Some(SwingWindow.awtRect(caret)))

  /** Also where the accessibility bridge finds where text is painted. */
  def latestGeometry: Option[FrameGeometry] = frameGeometry.get()

  def bounds: Option[Rectangle] =
    fieldCaret
      .get()
      .orElse(frameGeometry.get().flatMap(_.caret))
      .map(SwingWindow.awtRect)
      .orElse(paintedCaret.get())
