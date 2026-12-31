package com.serenity.ui.layout

/** The row of a title bar the application draws (#2380): the menu titles from the start, the window's title centred,
  * and the window's controls at the end, or at the start where the OS puts them there. The title is left out where it
  * would run into the menu titles or the controls; nothing else gives way to it.
  */
object TitleBarSurfaceComposition:

  /** What the row shows. `menuTitles` is empty while the menu bar is not shown. */
  final case class Row(
      menuTitles: List[String],
      openMenu: Option[Int],
      letters: List[Option[Int]],
      title: String,
      controls: WindowControlLayout,
      maximized: Boolean,
      hovered: Option[WindowControlKind] = None
  )

  val ControlCells = 4

  private val ControlFocusPrefix = "window-control-"

  def controlFocusId(kind: WindowControlKind): SurfaceFocusId =
    SurfaceFocusId(ControlFocusPrefix + kind.toString.toLowerCase(java.util.Locale.ROOT))

  def controlKindOf(id: SurfaceFocusId): Option[WindowControlKind] =
    WindowControlKind.values.find(kind => controlFocusId(kind) == id)

  def forRow(row: Row, rect: LayoutRect): ResolvedSurfaceComposition =
    val kinds         = row.controls.controls.map(shown(_, row.maximized))
    val controlsWidth = kinds.size * ControlCells
    val onLeft        = row.controls.placement == WindowControlPlacement.Left
    val controlsStart = if onLeft then rect.x else rect.x + rect.width - controlsWidth
    val menusRect =
      if onLeft then LayoutRect(rect.x + controlsWidth, rect.y, math.max(0, rect.width - controlsWidth), rect.height)
      else LayoutRect(rect.x, rect.y, math.max(0, rect.width - controlsWidth), rect.height)
    val menus = MenuBarSurfaceComposition.forTitles(row.menuTitles, row.openMenu, menusRect, row.letters)
    val controls = kinds.zipWithIndex.map { (kind, index) =>
      SurfacePaintBox(
        kind = SurfacePaintKind.WindowControl,
        rect = pixels(LayoutRect(controlsStart + index * ControlCells, rect.y, ControlCells, rect.height)),
        focusId = Some(controlFocusId(kind)),
        semanticLabel = Some(kind.accessibleName),
        selected = row.hovered.contains(kind)
      )
    }
    val menusEnd = menus.paintBoxes.map(box => box.rect.x + box.rect.width).maxOption.getOrElse(menusRect.x.toDouble)
    val title    = titleBox(row.title, rect, menusRect.x.toDouble, menusEnd, controlsStart, controlsWidth)
    val bounds   = pixels(rect)
    val controlHits = controls.flatMap(box =>
      box.focusId.map(id => SurfaceHitRegion(box.rect, id, None, box.semanticLabel.getOrElse("")))
    )
    ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = menus.paintBoxes ++ title.toList ++ controls,
      hitRegions = menus.hitRegions ++ controlHits,
      focusOrder = menus.focusOrder ++ controls.flatMap(_.focusId)
    )

  private def shown(kind: WindowControlKind, maximized: Boolean): WindowControlKind =
    if maximized && kind == WindowControlKind.Maximize then WindowControlKind.Restore else kind

  /** Centred in the whole row, if it overlaps neither the menu titles nor the controls. */
  private def titleBox(
    title: String,
    rect: LayoutRect,
    menusStart: Double,
    menusEnd: Double,
    controlsStart: Int,
    controlsWidth: Int
  ): Option[SurfacePaintBox] =
    val start                                          = rect.x + (rect.width - title.length) / 2
    val end                                            = start + title.length
    def overlaps(from: Double, until: Double): Boolean = from < until && start < until && from < end
    Option.when(
      title.nonEmpty && start >= rect.x && end <= rect.x + rect.width && !overlaps(menusStart, menusEnd) &&
        !overlaps(controlsStart.toDouble, (controlsStart + controlsWidth).toDouble)
    )(
      SurfacePaintBox(
        kind = SurfacePaintKind.Text,
        rect = pixels(LayoutRect(start, rect.y, title.length, rect.height)),
        text = Some(title),
        semanticLabel = Some(title)
      )
    )

  private def pixels(rect: LayoutRect): LogicalPixelRect =
    LogicalPixelRect(rect.x.toDouble, rect.y.toDouble, rect.width.toDouble, rect.height.toDouble)
