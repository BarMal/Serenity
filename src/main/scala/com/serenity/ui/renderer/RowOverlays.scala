package com.serenity.ui.renderer

/** What a row paints over the document after its own text (#3225): a chapter note's faded overview on a blank line, or
  * the cursor readout. Comparing two frames' overlays finds the rows to repaint, since no buffer damage reports these.
  */
enum RowOverlay:
  case Ghost(text: String)
  case Readout(text: String, xPx: Float)

object RowOverlays:

  /** Each row's overlay: its ghost, if any, with the readout on the row it was placed on. */
  def of(rowGhosts: Vector[Option[String]], readout: Option[ReadoutPlacement.Placed]): Vector[Option[RowOverlay]] =
    val rows    = readout.fold(rowGhosts.size)(placed => rowGhosts.size.max(placed.row + 1))
    val ghosted = (0 until rows).map(row => rowGhosts.lift(row).flatten.map(RowOverlay.Ghost(_))).toVector
    readout.fold(ghosted)(placed => ghosted.updated(placed.row, Some(RowOverlay.Readout(placed.text, placed.xPx))))

  def hasReadout(overlays: Vector[Option[RowOverlay]]): Boolean =
    overlays.exists {
      case Some(RowOverlay.Readout(_, _)) => true
      case _                              => false
    }

  /** The rows whose overlay differs from the one on the row of the previous frame `previousRowOf` says it was moved
    * from, a row past either end having none.
    */
  def changedRows(
    previous: Vector[Option[RowOverlay]],
    current: Vector[Option[RowOverlay]],
    previousRowOf: Int => Int = identity
  ): Set[Int] =
    (0 until previous.size.max(current.size))
      .filter(row => previous.lift(previousRowOf(row)).flatten != current.lift(row).flatten)
      .toSet
