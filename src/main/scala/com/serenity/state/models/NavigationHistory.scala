package com.serenity.state.models

final case class NavigationPoint(
    paneId: PaneId,
    bufferId: BufferId,
    cursor: CursorPosition
)

final case class HoveredEditorTarget(
    paneId: PaneId,
    bufferId: BufferId,
    cursor: CursorPosition
)

/** The text position the last press or click landed on. `pressedAt` is where the pointer was for a press whose click
  * has not come yet, and `clickCount` which of a series it was, so a drag from a double click goes on by words.
  */
final case class ClickedEditorTarget(
    paneId: PaneId,
    bufferId: BufferId,
    cursor: CursorPosition,
    clickCount: Int = 1,
    pressedAt: Option[PointerPosition] = None
)

final case class PointerPosition(col: Int, row: Int, pixel: Option[(Int, Int)]):

  /** Whether a click here can have been pressed at `press`: a hand moves the pointer a little between the two. */
  def isClickOf(press: PointerPosition): Boolean =
    pixel.zip(press.pixel) match
      case Some(((x, y), (pressX, pressY))) =>
        math.abs(x - pressX) <= PointerPosition.ClickSlopPx && math.abs(y - pressY) <= PointerPosition.ClickSlopPx
      case None => col == press.col && row == press.row

object PointerPosition:
  private val ClickSlopPx = 4

/** Jump-history navigation: every write moves an entry between `backStack` and `forwardStack`. */
final case class NavigationHistory(
    backStack: List[NavigationPoint] = Nil,
    forwardStack: List[NavigationPoint] = Nil
)
