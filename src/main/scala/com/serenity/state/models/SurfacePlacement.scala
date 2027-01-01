package com.serenity.state.models

import com.serenity.config.CornerPosition

enum SurfacePlacement:
  case AboveCursor
  case BelowCursor

  /** A screen corner, for a floating overlay panel assigned an edge/corner position (issue #1310, mode 3) rather than
    * anchored to the cursor -- laid out by `LayoutEngine.calculateCornerOverlayStack`, stacking as a list when more
    * than one surface shares the same corner.
    */
  case Corner(position: CornerPosition)

  /** The notice strip (#2570 item 9): one full-width band along the top or the bottom edge of the window, which edge
    * being the `notices.placement` setting, so a notice never carries it.
    */
  case Strip

  /** The whole top row of the screen, over whatever is there: the fallback header. */
  case TopEdge

  /** Kept where the user put it, over the text, instead of following the cursor: `column` and `row` are cells from the
    * text area's origin, so it stays put as the cursor moves and keeps its place when the window resizes.
    */
  case Pinned(column: Int, row: Int)

  /** Under a title of the in-app menu bar: its left edge at `column`, a cell of the window, and its top on the row
    * below the bar, moved left where it would leave the window.
    */
  case UnderTitle(column: Int)

  /** With its top left corner at a cell of the window, where the pointer was; turned to the other side of it, or moved,
    * where it would leave the window.
    */
  case AtPointer(column: Int, row: Int)

  /** A submenu beside the row `row` of the menu it opened from, the one before it in the chain of open menus: to that
    * menu's right, or to its left where the window ends first.
    */
  case BesideRow(row: Int)
