package com.serenity.ui.layout

import com.serenity.config.ListRowShape
import com.serenity.state.models.{ListChoice, ListPicker}
import com.serenity.ui.widget.{Loadable, TextField}

/** The one composition every [[ListPicker]] is drawn with: its title -- or what it is waiting on -- then its query if
  * it has one, then its choices, or a row saying they are loading, there are none, or why they couldn't be read. Under
  * choices its source can still add to, a muted row counts what is loaded.
  */
object ListPickerComposition:

  /** At most this many choices show at once; the list scrolls to keep the highlighted one among them. */
  val VisibleRows: Int = 8

  private val ActionIdPrefix = "list-choice-"

  def choiceActionId(index: Int): SurfaceActionId = SurfaceActionId(s"$ActionIdPrefix$index")

  /** The choice a hit region's action id names -- only ever one [[choiceActionId]] produced. */
  def choiceIndex(actionId: String): Option[Int] =
    Option.when(actionId.startsWith(ActionIdPrefix))(actionId.stripPrefix(ActionIdPrefix)).flatMap(_.toIntOption)

  def forPicker(
    picker: ListPicker,
    frameRect: LayoutRect,
    measure: TextMeasure = TextMeasure.Cells,
    listRowShape: ListRowShape = ListRowShape.OneLine,
    cellGrid: Boolean = false
  ): ResolvedSurfaceComposition =
    if picker.bar then forBar(picker, frameRect, measure)
    else forList(picker, frameRect, measure, listRowShape, cellGrid)

  /** The query row alone, then any refusal reason: no title, no choices and no key hints. */
  private def forBar(picker: ListPicker, frameRect: LayoutRect, measure: TextMeasure): ResolvedSurfaceComposition =
    val content  = SurfaceFrameLayout(frameRect).contentRect
    val bounds   = ModalSurfaceComposition.logicalRect(content.x, content.y, content.width, content.height)
    val queryRow = picker.query.toList.flatMap(field => queryRowBoxes(picker, field, bounds, measure, row = 0))
    val messageRow = picker.message.map(text =>
      ModalSurfaceComposition.textBox(text, ModalSurfaceComposition.rowRect(bounds, 1), tone = OverlayTone.Muted)
    )
    ModalSurfaceComposition.plan(bounds, queryRow ++ messageRow)

  private def forList(
    picker: ListPicker,
    frameRect: LayoutRect,
    measure: TextMeasure,
    listRowShape: ListRowShape,
    cellGrid: Boolean
  ): ResolvedSurfaceComposition =
    val content = SurfaceFrameLayout(frameRect).contentRect
    val bounds  = ModalSurfaceComposition.logicalRect(content.x, content.y, content.width, content.height)
    val header = ModalSurfaceComposition.textBox(
      picker.pending.flatMap(_.waitingLabel).getOrElse(picker.title),
      ModalSurfaceComposition.rowRect(bounds, 0)
    )
    val queryRow       = picker.query.toList.flatMap(field => queryRowBoxes(picker, field, bounds, measure, row = 1))
    val firstChoiceRow = 1 + picker.query.size
    val wrap           = ModalWrap.ofContent(content.width, measure)
    def messageRows(text: String, tone: OverlayTone) =
      wrap.lines(text).zipWithIndex.map { (line, offset) =>
        ModalSurfaceComposition.textBox(
          line,
          ModalSurfaceComposition.rowRect(bounds, firstChoiceRow + offset),
          tone = tone
        )
      }
    val rows = picker.items match
      case Loadable.Loading(_)     => messageRows("Loading…", OverlayTone.Muted)
      case Loadable.Empty(text)    => messageRows(text, OverlayTone.Muted)
      case Loadable.Failed(text)   => messageRows(text, OverlayTone.Error)
      case Loadable.Ready(choices) =>
        // The gap row is split: the choices are drawn half a row early, leaving half a cell above and below them.
        val gapRows = headerGapRows(choices.items.nonEmpty, cellGrid)
        val lift    = if gapRows > 0 then SurfaceFrameLayout.HeaderGapLiftRows else 0.0
        val listTop = firstChoiceRow + gapRows
        val room    = content.height - listTop - (if picker.hasMore then 1 else 0) - trailingRows(picker)
        val visible = fitted(choices.visible(VisibleRows).toList, choices.selected, room, listRowShape, cellGrid)
        val headed  = visible.zip(rowsAbove(visible, cellGrid))
        val tops = headed.scanLeft(listTop.toDouble) {
          case (top, ((choice, _), above)) => top + above + choiceHeight(choice, listRowShape, cellGrid)
        }
        val choiceRows = headed.zip(tops).flatMap {
          case (((choice, index), above), top) =>
            val choiceTop = top + above
            val rect      = rowAt(bounds, choiceTop - lift, choiceHeight(choice, listRowShape, cellGrid))
            val listParts = Option.when(choice.columns)(partsOf(choice))
            // A heading sits on the row just above its choice; any further room above it is air.
            val headingBox = choice.section.filter(_ => above > 0).map { section =>
              ModalSurfaceComposition
                .textBox(section, rowAt(bounds, choiceTop - 1 - lift), tone = OverlayTone.Muted)
                .copy(kind = SurfacePaintKind.Heading, bold = true)
            }
            headingBox.toList :+ ModalSurfaceComposition.textBox(
              rowText(choice),
              rect,
              selected = choices.selected.contains(index),
              segments = listParts.fold(columnSegments(choice))(_.segments),
              layout = listParts.fold(
                if isColumned(choice) then SurfacePaintLayout.Columns else SurfacePaintLayout.Plain
              )(SurfacePaintLayout.List(listRowShape, _)),
              focusId = Some(SurfaceFocusId(choiceActionId(index).value)),
              actionId = Some(choiceActionId(index))
            )
        }
        val moreRow = Option.when(picker.hasMore)(
          ModalSurfaceComposition.textBox(
            s"${choices.items.size} loaded, more available",
            rowAt(bounds, tops.lastOption.getOrElse(listTop.toDouble)),
            tone = OverlayTone.Muted
          )
        )
        choiceRows ++ moreRow
    val afterRows =
      rows.map(box => math.ceil(box.rect.y - bounds.y + box.rect.height).toInt).maxOption.getOrElse(firstChoiceRow)
    val messageRow = picker.message.map(text =>
      ModalSurfaceComposition.textBox(
        text,
        ModalSurfaceComposition.rowRect(bounds, afterRows),
        tone = OverlayTone.Muted
      )
    )
    val footerRow = shownFooter(picker).map(text =>
      ModalSurfaceComposition.textBox(
        picker.completion.fold(text)(_ => KeyHintVocabulary.completing(text)),
        ModalSurfaceComposition.rowRect(bounds, afterRows + messageRow.size),
        tone = OverlayTone.Muted
      )
    )
    ModalSurfaceComposition.plan(bounds, header :: queryRow ++ rows ++ messageRow ++ footerRow)

  /** The query field, then -- while a counting picker's query matched something -- a muted count at the row's right
    * end, the field stopping a cell short of it. The count is a list row's trailing part, so it keeps the same right
    * margin as the choices' key hints below it. In the bar, where the label is all that says what Enter runs, the count
    * gives way to a label it would cut, the field then stopping a cell short of the row's end.
    */
  private def queryRowBoxes(
    picker: ListPicker,
    field: TextField,
    bounds: LogicalPixelRect,
    measure: TextMeasure,
    row: Int
  ): List[SurfacePaintBox] =
    val rowRect = ModalSurfaceComposition.rowRect(bounds, row)
    val ghost   = ghostOf(picker, field)
    val count   = resultCount(picker).orElse(noMatches(picker))
    val kept    = count.filterNot(text => picker.bar && crowds(field, ghost, text, rowRect, measure))
    kept.fold {
      val width = if count.isDefined then math.max(0.0, rowRect.width - 1) else rowRect.width
      List(queryBox(field, rowRect.copy(width = width), ghost))
    } { text =>
      val cells     = countCellsOf(text, measure)
      val count     = rowRect.copy(x = rowRect.right - cells, width = cells.toDouble)
      val counted   = OverlaySegment(text, tone = OverlayTone.Muted)
      val fieldRect = rowRect.copy(width = math.max(0.0, rowRect.width - cells - 1))
      List(
        queryBox(field, fieldRect, ghost),
        ModalSurfaceComposition.textBox(
          text,
          count,
          segments = List(counted),
          layout = SurfacePaintLayout.List(
            ListRowShape.OneLine,
            ListRowParts(title = OverlaySegment(""), description = None, trailing = Some(counted))
          ),
          tone = OverlayTone.Muted
        )
      )
    }

  /** Whether the query and what follows it would not fit whole in the field beside `countText`. */
  private def crowds(
    field: TextField,
    ghost: Option[QueryGhost],
    countText: String,
    rowRect: LogicalPixelRect,
    measure: TextMeasure
  ): Boolean =
    val shown = ghost.fold("") {
      case QueryGhost.Rest(text)       => text
      case QueryGhost.Elsewhere(label) => s" → $label"
    }
    cellsOf(field.text + shown, measure) > rowRect.width - countCellsOf(countText, measure) - 1

  /** The bar's count at zero: that the query matched nothing, in the same words whatever the source calls it. */
  private def noMatches(picker: ListPicker): Option[String] =
    picker.items match
      case Loadable.Empty(_) if picker.bar && picker.queryText.nonEmpty => Some(ListPicker.NoMatches)
      case _                                                            => None

  private def resultCount(picker: ListPicker): Option[String] =
    picker.items.toOption
      .map(_.items.size)
      .filter(matched => picker.countResults && matched > 0 && picker.queryText.nonEmpty)
      .map { matched =>
        if picker.countIsLowerBound then s"$matched+ results"
        else if matched == 1 then "1 result"
        else s"$matched results"
      }

  /** Cells enough for `text` between the insets a measuring surface keeps on either side of a row's text. */
  private def cellsOf(text: String, measure: TextMeasure): Int =
    measure match
      case TextMeasure.Cells => CellWrapping.cellsOf(text)
      case TextMeasure.Pixels(font, cellPx, insetPx, advances) =>
        math.ceil((advances.advanceOf(text, font) + 2 * insetPx) / cellPx).toInt

  /** Cells for the count's box. "No matches", unlike a count of mostly digits, is wider in the interface font than
    * its characters are in cells once the row's insets are taken, so laid out in cells it gets a cell more; its text
    * stays right-aligned.
    */
  private def countCellsOf(text: String, measure: TextMeasure): Int =
    measure match
      case TextMeasure.Cells if text == ListPicker.NoMatches => cellsOf(text, measure) + 1
      case _                                                 => cellsOf(text, measure)

  def frameHeight(
    picker: ListPicker,
    wrap: ModalWrap,
    listRowShape: ListRowShape = ListRowShape.OneLine,
    cellGrid: Boolean = false
  ): Int =
    if picker.bar then SurfaceFrameLayout.DefaultBorderCells * 2 + 1 + picker.message.size
    else listFrameHeight(picker, wrap, listRowShape, cellGrid)

  private def listFrameHeight(picker: ListPicker, wrap: ModalWrap, listRowShape: ListRowShape, cellGrid: Boolean): Int =
    val rows = picker.items match
      case Loadable.Ready(choices) =>
        headerGapRows(choices.items.nonEmpty, cellGrid) +
          math.ceil(listedRows(choices.visible(VisibleRows).toList, listRowShape, cellGrid)).toInt +
          (if picker.hasMore then 1 else 0)
      case Loadable.Loading(_)   => 1
      case Loadable.Empty(text)  => wrap.lines(text).size
      case Loadable.Failed(text) => wrap.lines(text).size
    SurfaceFrameLayout.DefaultBorderCells * 2 + 1 + picker.query.size + rows + picker.message.size +
      shownFooter(picker).size

  /** The row a list of choices gives to the half-cell gaps above and below it, on a surface that draws in pixels. */
  private def headerGapRows(hasChoices: Boolean, cellGrid: Boolean): Int =
    if hasChoices && SurfaceFrameLayout.headerGapFor(cellGrid) then 1 else 0

  private def shownFooter(picker: ListPicker): Option[String] =
    picker.footer.filter(_ => picker.items.toOption.exists(_.items.nonEmpty))

  /** Label-less, and outside the hit regions: a click anywhere in the picker already leaves typing going here. */
  private def queryBox(field: TextField, rect: LogicalPixelRect, ghost: Option[QueryGhost]): SurfacePaintBox =
    SurfacePaintBox(
      SurfacePaintKind.TextInput,
      rect,
      text = Some(field.text),
      semanticLabel = Some(field.text),
      cursorOffset = Some(field.caret),
      ghost = ghost
    )

  /** The rest of a label the query starts; or, in the bar, what Enter would run when the query did not start its label
    * -- never while the caret is inside the query, nor after a query that already is the label.
    */
  private def ghostOf(picker: ListPicker, field: TextField): Option[QueryGhost] =
    picker.completion
      .map(label => QueryGhost.Rest(label.drop(field.text.length)))
      .orElse(
        Option
          .when(picker.bar && field.selection.isEmpty && field.caret == field.text.length)(barGhost(picker, field.text))
          .flatten
      )

  private def barGhost(picker: ListPicker, typed: String): Option[QueryGhost] =
    picker.items match
      case Loadable.Ready(choices) =>
        choices.selectedItem
          .filter(choice => choice.disabledReason.isEmpty && !choice.label.equalsIgnoreCase(typed.trim))
          .map(choice => QueryGhost.Elsewhere(choice.label))
      case _ => None

  /** The rows under the choices: a refusal reason, then the key hints. */
  private def trailingRows(picker: ListPicker): Int = picker.message.size + shownFooter(picker).size

  /** The window's choices that fit `room` rows. A frame capped by the viewport has less room than the window asks for,
    * so choices go from the bottom until the highlighted one is last, then from the top: moving down scrolls.
    */
  private def fitted(
    window: List[(ListChoice, Int)],
    selected: Option[Int],
    room: Int,
    shape: ListRowShape,
    cellGrid: Boolean
  ): List[(ListChoice, Int)] =
    def height(shown: List[(ListChoice, Int)]) = listedRows(shown, shape, cellGrid)
    def trim(shown: List[(ListChoice, Int)]): List[(ListChoice, Int)] =
      if shown.size <= 1 || height(shown) <= room.toDouble then shown
      else if selected.exists(index => shown.lastOption.exists(_._2 == index)) then trim(shown.drop(1))
      else trim(shown.dropRight(1))
    trim(window)

  /** The rows `shown` choices take, the headings above them and their air included. */
  private def listedRows(shown: List[(ListChoice, Int)], shape: ListRowShape, cellGrid: Boolean): Double =
    shown.map((choice, _) => choiceHeight(choice, shape, cellGrid)).sum + rowsAbove(shown, cellGrid).sum

  /** The rows above each of `shown` that are not another choice's: none, or its section's heading when it opens one --
    * after the first heading, with half a row of air above it on a surface that draws in pixels, so it does not read as
    * the line under the choice before it.
    */
  private def rowsAbove(shown: List[(ListChoice, Int)], cellGrid: Boolean): List[Double] =
    val air = if SurfaceFrameLayout.headerGapFor(cellGrid) then HeadingAirRows else 0.0
    shown
      .scanLeft((Option.empty[String], false, 0.0)) {
        case ((previous, headed, _), (choice, _)) =>
          val opens = choice.section.isDefined && choice.section != previous
          (choice.section, headed || opens, if !opens then 0.0 else if headed then 1.0 + air else 1.0)
      }
      .drop(1)
      .map(_._3)

  private val HeadingAirRows: Double = 0.5

  /** A row `top` rows down `bounds` -- a fraction where the list carries half rows of air -- cut to the bounds. */
  private def rowAt(bounds: LogicalPixelRect, top: Double, height: Int = 1): LogicalPixelRect =
    LogicalPixelRect(
      bounds.x,
      bounds.y + top,
      bounds.width,
      math.min(height.toDouble, math.max(0.0, bounds.bottom - bounds.y - top))
    )

  /** A command picker choice is a list row, as tall as a two-line row is on this surface when two-line; every other
    * choice keeps one row.
    */
  private def choiceHeight(choice: ListChoice, shape: ListRowShape, cellGrid: Boolean): Int =
    if choice.columns && shape == ListRowShape.TwoLine then SurfaceFrameLayout.twoLineRows(cellGrid) else 1

  private def partsOf(choice: ListChoice): ListRowParts =
    val titleTone = if choice.disabledReason.isDefined then OverlayTone.Muted else OverlayTone.Normal
    ListRowParts(
      title = OverlaySegment(choice.label, tone = titleTone),
      description = shownDetail(choice).filter(_.nonEmpty).map(OverlaySegment(_, tone = OverlayTone.Muted)),
      trailing =
        choice.hint.filter(_ => choice.disabledReason.isEmpty).map(OverlaySegment(_, tone = OverlayTone.Muted)),
      titleMatches = choice.matched
    )

  private def rowText(choice: ListChoice): String =
    shownDetail(choice).fold(choice.label)(detail => s"${choice.label}  $detail")

  private def shownDetail(choice: ListChoice): Option[String] =
    choice.disabledReason.orElse(choice.detail)

  /** Only choices with a hint or a refusal reason are laid out in columns; a plain choice keeps its one-line row. */
  private def isColumned(choice: ListChoice): Boolean =
    choice.columns || choice.hint.isDefined || choice.disabledReason.isDefined

  /** The same columns the command palette's rows use: label, muted detail, then the hint on the right. */
  private def columnSegments(choice: ListChoice): List[OverlaySegment] =
    if !isColumned(choice) then Nil
    else
      val labelTone = if choice.disabledReason.isDefined then OverlayTone.Muted else OverlayTone.Normal
      OverlaySegment(choice.label, tone = labelTone) ::
        OverlaySegment(shownDetail(choice).getOrElse(""), tone = OverlayTone.Muted) ::
        choice.hint.map(OverlaySegment(_, tone = labelTone)).toList
