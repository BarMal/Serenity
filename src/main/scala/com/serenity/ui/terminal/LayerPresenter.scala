package com.serenity.ui.terminal

import java.awt.Cursor

import com.serenity.ui.renderer.ThumbPaint

/** A GPU layer standing in for the canvas's own painting: the base frame lives in the layer, which has no
  * `BufferedImage` for the window to fill carets over, so the window hands the carets and the pointer cursor to it.
  */
trait LayerPresenter:

  def baseAvailable: Boolean

  /** The scrollbar thumbs and, over them, the carets to fill over the base frame from now on. */
  def showOverlay(thumbs: scala.List[ThumbPaint], carets: scala.List[SwingWindow.CaretPaint]): Unit

  def setCursor(cursor: Cursor): Unit

  /** `callback` is called, on the event thread, each time the layer has drawn a frame. */
  def onRendered(callback: () => Unit): Unit

  /** `callback` is called each time a frame is handed to the layer, from the thread that publishes it. */
  def onPublished(callback: () => Unit): Unit = ()

  /** `callback` is called, on the event thread, as each draw of the layer starts. */
  def onDrawStarted(callback: () => Unit): Unit = ()

  /** Whether [[onDrawEnded]] is called. A layer that draws its frame after the render callback has returned says so. */
  def tellsWhenDrawsEnd: Boolean = false

  /** `callback` is called, on the event thread, once a draw's frame has been replayed, flushed and swapped, with the
    * nanoseconds that end took to reach the event thread.
    */
  def onDrawEnded(callback: Long => Unit): Unit = ()

  /** How many frames have been published to the layer, and how many of them its latest draw showed. */
  def publishedFrames: Int = 0

  def shownFrames: Int = 0

  /** The render API the layer ended up with, which is a software one where the GPU's could not start. */
  def renderApi: String

  /** The graphics adapter the layer was set up on, as the toolkit names it, once it is known. */
  def deviceName: Option[String] = None

  /** What the layer's draws have cost so far; a presenter that does not measure reports [[LayerDrawStats.None]]. */
  def drawStats: LayerDrawStats = LayerDrawStats.None

  def dispose(): Unit

/** How a layer's draws went: how many, against how many published frames, and the mean milliseconds in each part of a
  * draw. `publishToRender` is the wait from a frame being published to the layer first drawing it, which is where time
  * spent behind other work on the event thread shows.
  */
final case class LayerDrawStats(
    renders: Int,
    publishes: Int,
    publishToRenderMeanMs: Double,
    publishToRenderMaxMs: Double,
    replayMeanMs: Double,
    caretsMeanMs: Double,
    syncMeanMs: Double,
    syncedDraws: Int = 0,
    gpuContext: Boolean = false,
    pictureOpsMean: Double = 0.0,
    pictureBytesMean: Double = 0.0,
    caretWaits: Int = 0,
    caretToRenderMeanMs: Double = 0.0,
    caretToRenderMaxMs: Double = 0.0
):

  def gpuSyncNote: String =
    if syncedDraws > 0 then s"$syncedDraws of $renders draws"
    else "not done (no GPU context on the canvas Skiko draws the layer with, which records into a picture)"

object LayerDrawStats:

  val None: LayerDrawStats = LayerDrawStats(0, 0, 0.0, 0.0, 0.0, 0.0, 0.0)
