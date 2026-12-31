package com.serenity.ui.layout

/** The in-app menu bar's row (#2380): its titles from the left, each a cell of space either side, the one whose menu is
  * open selected. A title that does not fit whole is left out.
  */
object MenuBarSurfaceComposition:

  private val FocusIdPrefix = "menu-bar-"

  private val PaddingCells = 1

  def focusId(index: Int): SurfaceFocusId = SurfaceFocusId(s"$FocusIdPrefix$index")

  def titleIndexOf(id: SurfaceFocusId): Option[Int] =
    Option.when(id.value.startsWith(FocusIdPrefix))(id.value.stripPrefix(FocusIdPrefix).toIntOption).flatten

  /** Where the title at `index` sits in `rect`, if it fits. */
  def titleRect(titles: List[String], index: Int, rect: LayoutRect): Option[LayoutRect] =
    placed(titles, rect).lift(index).map(_._2)

  /** `letters` are the indices in each title of its letter for Alt, underlined; empty while none are shown. */
  def forTitles(
    titles: List[String],
    open: Option[Int],
    rect: LayoutRect,
    letters: List[Option[Int]] = Nil
  ): ResolvedSurfaceComposition =
    val shown = placed(titles, rect).zipWithIndex
    val boxes = shown.map {
      case ((title, at), index) =>
        val selected = open.contains(index)
        SurfacePaintBox(
          kind = SurfacePaintKind.Text,
          rect = pixels(at),
          text = Some(padded(title)),
          focusId = Some(focusId(index)),
          semanticLabel = Some(s"$title menu"),
          selected = selected,
          segments = letters
            .lift(index)
            .flatten
            .toList
            .map(letter => OverlaySegment(padded(title), selected = selected, mnemonic = Some(letter + PaddingCells)))
        )
    }
    val bounds = pixels(rect)
    ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = boxes,
      hitRegions = boxes.flatMap(box =>
        box.focusId.map(id => SurfaceHitRegion(box.rect, id, None, box.semanticLabel.getOrElse("")))
      ),
      focusOrder = boxes.flatMap(_.focusId)
    )

  private def padded(title: String): String = " " * PaddingCells + title + " " * PaddingCells

  private def placed(titles: List[String], rect: LayoutRect): List[(String, LayoutRect)] =
    val widths = titles.map(padded(_).length)
    val starts = widths.scanLeft(rect.x)(_ + _)
    titles
      .lazyZip(starts)
      .lazyZip(widths)
      .collect {
        case (title, x, width) if x + width <= rect.x + rect.width => title -> LayoutRect(x, rect.y, width, rect.height)
      }
      .toList

  private def pixels(rect: LayoutRect): LogicalPixelRect =
    LogicalPixelRect(rect.x.toDouble, rect.y.toDouble, rect.width.toDouble, rect.height.toDouble)
