package com.serenity.ui.layout

import com.serenity.config.StartPageStyle
import com.serenity.state.models.{StartupAction, StartupPage}

/** One line of the start page's sections. `Action` carries the index the page knows its action by. */
enum StartPageLine:
  case Title(text: String)
  case Heading(text: String)
  case Action(index: Int, action: StartupAction)
  case Status(text: String)
  case Hint(text: String)

final case class StartPageBand(line: StartPageLine, yPx: Int, heightPx: Int)

/** Where the start page's sections stand: every band is `columnWidthPx` wide from `columnXPx`, so drawing and clicking
  * agree without either measuring text. Hints span the window at its bottom edge.
  */
final case class StartPageLayout(bands: List[StartPageBand], columnXPx: Int, columnWidthPx: Int):

  def actionAt(xPx: Int, yPx: Int): Option[Int] =
    Option
      .when(xPx >= columnXPx && xPx < columnXPx + columnWidthPx)(
        bands.collectFirst {
          case StartPageBand(StartPageLine.Action(index, _), top, height) if yPx >= top && yPx < top + height => index
        }
      )
      .flatten

object StartPageLayout:

  private val ColumnCells = 58
  private val MarginCells = 2

  /** The action a click at (`xPx`, `yPx`) lands on, in whichever `style` the page is drawn. */
  def actionAt(
    page: StartupPage,
    style: StartPageStyle,
    viewport: ViewportSize,
    codeMetrics: CellMetrics,
    uiMetrics: CellMetrics
  )(xPx: Int, yPx: Int): Option[Int] =
    style match
      case StartPageStyle.Plain => page.actionIndexAtPixel(xPx, yPx, viewport, codeMetrics, uiMetrics)
      case _                    => of(page, viewport, codeMetrics, uiMetrics).actionAt(xPx, yPx)

  def of(
    page: StartupPage,
    viewport: ViewportSize,
    codeMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    showHints: Boolean = true
  ): StartPageLayout =
    val lineHeight  = math.max(codeMetrics.lineHeight, uiMetrics.lineHeight)
    val columnCells = math.max(1, math.min(ColumnCells, viewport.width - 2 * MarginCells))
    val columnWidth = columnCells * codeMetrics.charWidth
    val columnX     = math.max(0, (viewport.width - columnCells) / 2) * codeMetrics.charWidth
    val heightPx    = viewport.height * codeMetrics.lineHeight
    val hints       = if showHints then hintLines(page) else Nil
    val hintsTop    = heightPx - hints.size * lineHeight
    val sections    = fitted(page, columnCells, lineHeight, hintsTop)
    val top         = math.max(0, (hintsTop - heightOf(sections, lineHeight)) / 2)
    val hintBands = hints.zipWithIndex.map((text, row) =>
      StartPageBand(StartPageLine.Hint(text), hintsTop + row * lineHeight, lineHeight)
    )
    // A window too short for the page keeps the page's own rows, and loses the hints they would run into.
    val placed = stacked(sections, top, lineHeight)
    val bottom = placed.lastOption.fold(0)(band => band.yPx + band.heightPx)
    StartPageLayout(
      placed.filter(band => band.yPx + band.heightPx <= heightPx) ++ hintBands.filter(_.yPx >= bottom),
      columnX,
      columnWidth
    )

  /** A row's height: half as tall again as its text on a pixel surface, and one row of a cell grid. */
  private def rowHeight(lineHeight: Int): Int = lineHeight + lineHeight / 2

  private type Block = List[StartPageLine]

  private def heightOf(blocks: List[Block], lineHeight: Int): Int =
    blocks.map(_.size * rowHeight(lineHeight)).sum + math.max(0, blocks.size - 1) * gap(lineHeight)

  private def gap(lineHeight: Int): Int = lineHeight

  private def stacked(blocks: List[Block], top: Int, lineHeight: Int): List[StartPageBand] =
    blocks
      .foldLeft((List.empty[StartPageBand], top)) {
        case ((bands, y), block) =>
          val height = rowHeight(lineHeight)
          val placed = block.zipWithIndex.map((line, row) => StartPageBand(line, y + row * height, height))
          (bands ++ placed, y + block.size * height + gap(lineHeight))
      }
      ._1

  /** The page's blocks, with the oldest recent entries left out until they fit in `roomPx`. The selected one always
    * stays, so moving through the page still reaches every entry.
    */
  private def fitted(page: StartupPage, columnCells: Int, lineHeight: Int, roomPx: Int): List[Block] =
    val entries = page.launchActions.zipWithIndex
    @annotation.tailrec
    def shrink(shown: List[(StartupAction, Int)]): List[Block] =
      val blocks    = blocksOf(page, shown, columnCells)
      val removable = shown.filter((action, index) => action.recent.nonEmpty && index != page.selectedIndex)
      if heightOf(blocks, lineHeight) <= roomPx || removable.isEmpty then blocks
      else
        val (files, folders) = removable.partition(_._1.recent.exists(!_.isFolder))
        val longer           = if folders.size > files.size then folders else if files.nonEmpty then files else folders
        shrink(shown.filterNot(entry => longer.lastOption.contains(entry)))
    shrink(entries)

  private def blocksOf(page: StartupPage, shown: List[(StartupAction, Int)], columnCells: Int): List[Block] =
    def section(heading: String)(belongs: StartupAction => Boolean): Block =
      shown.filter((action, _) => belongs(action)) match
        case Nil     => Nil
        case members => StartPageLine.Heading(heading) :: members.map((a, i) => StartPageLine.Action(i, a))
    List(
      List(StartPageLine.Title(page.title)),
      section("Start")(_.recent.isEmpty),
      section("Recent files")(_.recent.exists(!_.isFolder)),
      section("Recent folders")(_.recent.exists(_.isFolder)),
      page.statusMessage.toList.flatMap(StartupPage.statusRows(_, columnCells)).map(StartPageLine.Status(_))
    ).filter(_.nonEmpty)

  private def hintLines(page: StartupPage): List[String] =
    "↑↓ Navigate  •  Enter Select  •  Esc Close" ::
      page.resume.map(hint => s"[Tab] ${hint.line}").toList ++
      Option
        .when(page.workflows.nonEmpty)(
          page.workflows
            .map(action => action.shortcut.fold(action.label)(key => s"[$key] ${action.label}"))
            .mkString("   ")
        )
        .toList
