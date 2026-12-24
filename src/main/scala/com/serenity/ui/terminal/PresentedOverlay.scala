package com.serenity.ui.terminal

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{CaretPaint, ThumbPaint}

/** The carets, and the scrollbar thumbs beneath them, a Swing window fills over its base frame. A frame's thumbs are
  * taken up with the carets that follow it, so they change on screen together with the frame they came with.
  */
final private[terminal] class PresentedOverlay:
  private val carets     = new AtomicReference[List[CaretPaint]](Nil)
  private val thumbs     = new AtomicReference[List[ThumbPaint]](Nil)
  private val nextThumbs = new AtomicReference[List[ThumbPaint]](Nil)
  private val caretRects = new AtomicReference[List[PixelRect]](Nil)

  def shownCarets: List[CaretPaint] = carets.get()
  def shownThumbs: List[ThumbPaint] = thumbs.get()

  /** Takes the carets off, as a new base frame does, giving back the ones that were shown. */
  def dropCarets(): List[CaretPaint] = carets.getAndSet(Nil)

  def thumbsFollow(next: List[ThumbPaint]): Unit = nextThumbs.set(next)

  /** Shows `next` carets with the thumbs the last frame brought, and gives the repaint that covers the base frame's
    * `baseDirtyRects` and every caret and thumb that moved, appeared or went.
    */
  def show(baseDirtyRects: Option[List[PixelRect]], next: List[CaretPaint]): SwingWindow.CanvasRepaint =
    val current = nextThumbs.get()
    carets.set(next)
    val before        = thumbs.getAndSet(current)
    val currentRects  = next.map(_.rect)
    val previousRects = caretRects.getAndSet(currentRects)
    SwingWindow.cursorRepaint(
      baseDirtyRects,
      previousRects ++ before.filterNot(current.contains).map(_.rect),
      currentRects ++ current.filterNot(before.contains).map(_.rect)
    )
