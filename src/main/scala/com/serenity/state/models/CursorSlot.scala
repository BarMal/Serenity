package com.serenity.state.models

/** Where around the cursor something is shown (#3225): above its line, below it, or after its end. Each slot holds one
  * thing at a time; the cursor readout takes the end of the line.
  */
enum CursorSlot:
  case Above, Below, EndOfLine

object CursorSlot:

  /** The slot a surface floats in, if it floats at the cursor. */
  def of(surface: UiSurface): Option[CursorSlot] =
    surface.presentation match
      case SurfacePresentation.Floating(_, SurfacePlacement.AboveCursor) => Some(Above)
      case SurfacePresentation.Floating(_, SurfacePlacement.BelowCursor) => Some(Below)
      case _                                                             => None
