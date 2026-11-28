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

  /** The whole top row of the screen, over whatever is there: the fallback header. */
  case TopEdge

  /** Kept where the user put it, over the text, instead of following the cursor: `column` and `row` are cells from the
    * text area's origin, so it stays put as the cursor moves and keeps its place when the window resizes.
    */
  case Pinned(column: Int, row: Int)
