package com.serenity.ui.renderer

import scala.annotation.unused

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.theme.TextStyle

/** Identity of the pixels a [[RenderSurface]] accumulates into: the backing object (typically the image it draws into)
  * by reference, whatever that object's own `equals` says. A Skia `Surface` compares and hashes by its native handle,
  * which closing it sets to zero, so a key that was the object itself changed its hash inside every map that held it
  * (#2881); this one keeps the hash it was made with for as long as anything holds it.
  */
final class SurfaceContentIdentity private (private val owner: AnyRef):

  override def equals(other: Any): Boolean =
    other match
      case that: SurfaceContentIdentity => owner eq that.owner
      case _                            => false

  override def hashCode: Int = System.identityHashCode(owner)

  override def toString: String = s"SurfaceContentIdentity(${owner.getClass.getSimpleName}@${hashCode.toHexString})"

object SurfaceContentIdentity:
  def apply(owner: AnyRef): SurfaceContentIdentity = new SurfaceContentIdentity(owner)

trait RenderSurface:

  /** Identity of the pixels this surface accumulates into, when it preserves what earlier frames drew.
    *
    * `Some(key)` promises two things: the surface still holds the pixels of the last frame flushed through a surface
    * reporting the same key, and [[clearViewportExcept]] genuinely preserves the rectangles it is handed. Renderers may
    * only skip redrawing unchanged content when a key is present. `None` — the default — means every frame starts from
    * unknown pixels and everything must be drawn.
    */
  def persistentContentKey: Option[SurfaceContentIdentity] = None

  /** The screen this surface paints. Successive frames of one window must agree on it even though each frame is a fresh
    * surface, or every frame starts a new entry in the per-screen records (#1798).
    */
  def screenIdentity: ScreenIdentity = ScreenIdentity(this)

  /** Whether this surface's pixel coordinates are real device pixels, finer than a cell. The renderer keeps and
    * repaints sub-cell bands of chrome and rows only on a surface that does; on one whose "pixel" is a cell it repaints
    * each chrome whole.
    */
  def addressesPixels: Boolean = false

  def setForegroundColor(color: RenderColor): Unit
  def setBackgroundColor(color: RenderColor): Unit
  def getBackgroundColor: RenderColor

  def clearViewport(color: RenderColor): Unit =
    setBackgroundColor(color)
    fillRect(0, 0, viewportWidth, viewportHeight, ' ')

  /** Clear the viewport to `color` while leaving the given logical-pixel rectangles untouched.
    *
    * The default clears everything, which is why callers must check [[persistentContentKey]] first: a surface without a
    * persistent key preserves nothing, so its caller has to redraw the content it would otherwise have skipped.
    *
    * `rows` are those of `preserved` that are rows of text. Where a device pixel is split between a rectangle and what
    * is cleared beside it, a row gives up its share, since a frame paints again whatever a kept row's ink puts there
    * ([[PreservedPixels.rowsToPaint]]); any other rectangle keeps it.
    */
  def clearViewportExcept(
    color: RenderColor,
    @unused preserved: List[PixelRect],
    @unused rows: List[PixelRect] = Nil
  ): Unit =
    clearViewport(color)

  def putString(x: Int, y: Int, s: String): Unit
  def fillRect(x: Int, y: Int, width: Int, height: Int, char: Char): Unit
  def enableStyle(style: TextStyle): Unit
  def disableStyle(style: TextStyle): Unit
  def devicePixelScaleX: Double = 1.0
  def devicePixelScaleY: Double = 1.0

  /** Character- and pixel-run text drawing. Required: every real surface must draw text. */
  def text: TextDrawing

  /** Pixel-addressed rect fills, image blits, and pixel-space translation. Required: every real surface must draw
    * carets and images.
    */
  def pixels: PixelDrawing

  /** Alpha compositing, when this surface supports it. `None` means callers must skip the effect rather than assume it
    * happened.
    */
  def effects: Option[Effects] = None

  /** Copying pixels the surface already holds, when it can. `None` means a row that moved has to be drawn again. */
  def pixelCopying: Option[PixelCopying] = None

  /** Panel borders and rectangular clipping, when this surface supports them. `None` means callers must fall back to
    * drawing without that chrome rather than assume it happened.
    */
  def panelOutlines: Option[PanelOutlineDrawing] = None

  /** Delegating the caret to this surface's own native cursor, when it has one. `None` means every caret this surface
    * draws is app-painted content -- the default, and what every GUI canvas keeps doing.
    */
  def hardwareCursor: Option[HardwareCursor] = None

  /** What drawing into this surface has cost so far, for the frame counters. A surface that counts nothing reports a
    * fresh, empty one.
    */
  def activity: SurfaceActivity = SurfaceActivity()

  def hideCursor(): Unit
  def viewportWidth: Int
  def viewportHeight: Int
  def flush(): Unit
