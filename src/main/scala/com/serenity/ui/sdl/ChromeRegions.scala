package com.serenity.ui.sdl

import scala.annotation.tailrec

import com.serenity.ui.sdl.SdlLayouts.HitTest

/** Where a window drawing its own title bar moves and resizes from, in its [[WindowUnits]], for SDL's hit-test.
  *
  * SDL asks on the thread that pumps events, on every pointer motion, and wants an answer without allocation, so
  * [[hitTest]] only reads. `controls` are carved out of `draggable`, so a press on them reaches the application. A
  * `resizeEdge` of 0 is a window that cannot be resized now, such as a maximised or full-screen one. A window that
  * `moves` itself has SDL pass the press on its draggable regions, so that a double click on them reaches it too.
  */
final case class ChromeRegions(
    width: Int,
    height: Int,
    draggable: IArray[SdlRect],
    controls: IArray[SdlRect],
    resizeEdge: Int,
    moves: ChromeRegions.MoveBy = ChromeRegions.MoveBy.Sdl
):

  def hitTest(x: Int, y: Int): HitTest =
    if x < 0 || y < 0 || x >= width || y >= height then HitTest.Normal
    else
      edgeAt(x, y) match
        case HitTest.Normal =>
          if ChromeRegions.anyContains(controls, x, y, 0) then HitTest.Normal
          else if ChromeRegions.anyContains(draggable, x, y, 0) then
            if moves == ChromeRegions.MoveBy.Sdl then HitTest.Draggable else HitTest.Normal
          else HitTest.Normal
        case edge => edge

  /** Whether a press at `x`, `y` moves the window, whoever starts the move. */
  def movesAt(x: Int, y: Int): Boolean =
    x >= 0 && y >= 0 && x < width && y < height && edgeAt(x, y) == HitTest.Normal &&
      !ChromeRegions.anyContains(controls, x, y, 0) && ChromeRegions.anyContains(draggable, x, y, 0)

  private def edgeAt(x: Int, y: Int): HitTest =
    val left   = x < resizeEdge
    val right  = x >= width - resizeEdge
    val top    = y < resizeEdge
    val bottom = y >= height - resizeEdge
    if top && left then HitTest.ResizeTopLeft
    else if top && right then HitTest.ResizeTopRight
    else if bottom && right then HitTest.ResizeBottomRight
    else if bottom && left then HitTest.ResizeBottomLeft
    else if top then HitTest.ResizeTop
    else if right then HitTest.ResizeRight
    else if bottom then HitTest.ResizeBottom
    else if left then HitTest.ResizeLeft
    else HitTest.Normal

object ChromeRegions:

  /** Who starts a move from the draggable regions: SDL at the press, or the window itself once a drag begins. */
  enum MoveBy:
    case Sdl, Application

  /** A window whose title bar and edges are the window manager's. */
  val None: ChromeRegions = ChromeRegions(0, 0, IArray.empty, IArray.empty, 0)

  @tailrec
  private def anyContains(rects: IArray[SdlRect], x: Int, y: Int, index: Int): Boolean =
    if index >= rects.length then false
    else
      val rect = rects(index)
      (x >= rect.x && x < rect.x + rect.width && y >= rect.y && y < rect.y + rect.height) ||
      anyContains(rects, x, y, index + 1)
