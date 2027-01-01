package com.serenity.ui.skia

import com.serenity.ui.renderer.DeviceArea

/** What a frame, or a swap, changed: device pixels of the window from its top left. */
private[skia] enum WindowChange:
  case Whole
  case Areas(areas: List[DeviceArea])

  def and(other: WindowChange): WindowChange =
    (this, other) match
      case (Areas(some), Areas(others)) => Areas(some ++ others)
      case _                            => Whole

private[skia] object WindowChange:

  val Nothing: WindowChange = Areas(Nil)

  /** More areas than this, or areas over most of the window, cost more as copies of their own than as one. */
  private val MostCopies     = 64
  private val LargestPartial = 0.75

  /** `change` as the copies to make for it: areas that share no pixel, or the whole window where that is less work. */
  def asCopies(change: WindowChange, widthPx: Int, heightPx: Int): WindowChange =
    change match
      case Whole => Whole
      case Areas(areas) =>
        val copies  = RasterCopyPlan.disjoint(areas.map(within(_, widthPx, heightPx)))
        val covered = copies.map(area => area.width.toLong * area.height).sum
        if copies.lengthIs > MostCopies || covered > widthPx.toLong * heightPx * LargestPartial then Whole
        else Areas(copies)

  private def within(area: DeviceArea, widthPx: Int, heightPx: Int): DeviceArea =
    val left = area.left.max(0)
    val top  = area.top.max(0)
    DeviceArea(
      left,
      top,
      (area.left + area.width).min(widthPx) - left,
      (area.top + area.height).min(heightPx) - top
    )

/** What each of the last swaps changed on a window, latest first (#2489). A window draws into its buffers in turn, so
  * the one it is handed next is some swaps old, and lacks what every swap since then changed.
  */
final private[skia] case class PresentLedger(swaps: List[WindowChange]):
  import PresentLedger.*

  /** With the swap about to be made, which changes `change`. */
  def swapping(change: WindowChange): PresentLedger = PresentLedger((change :: swaps).take(OldestAge))

  /** What a buffer lacks to show the swap about to be made, when it was last shown `age` swaps ago: everything where
    * the age is not known or goes back further than was kept.
    */
  def lackedAt(age: Option[Int]): WindowChange =
    age match
      case Some(swapsAgo) if swapsAgo >= 1 && swapsAgo <= swaps.length =>
        swaps.take(swapsAgo).fold(WindowChange.Nothing)(_.and(_))
      case _ => WindowChange.Whole

private[skia] object PresentLedger:

  /** Compositors hand out two or three buffers, a fourth at a pinch. */
  val OldestAge: Int = 4

  val empty: PresentLedger = PresentLedger(Nil)
