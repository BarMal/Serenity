package com.serenity.ui.layout

import com.serenity.config.{HotkeyTrigger, ModalKeyAction, shown}
import com.serenity.state.models.*
import com.serenity.ui.layout.ModalSurfaceComposition.{
  cellsOf,
  inputBox,
  labelCells,
  logicalRect,
  plan,
  rowRect,
  textBox
}

/** Find: its field with the count at the field's right, then its options, then what is wrong with a pattern. */
private[layout] object FindComposition:

  private val Label     = "Find"
  private val CheckMark = "✓ "

  /** No row is reserved for results: one visible row would only repeat the count, and the panel would grow as the query
    * settles.
    */
  def frameHeight(find: Modal.Find, wrap: ModalWrap): Int =
    SurfaceFrameLayout.DefaultBorderCells * 2 + 2 + errorLines(find, wrap).size

  def forFind(
    find: Modal.Find,
    frameRect: LayoutRect,
    modalBindings: Map[ModalKeyAction, List[HotkeyTrigger]],
    measure: TextMeasure
  ): ResolvedSurfaceComposition =
    val content = SurfaceFrameLayout(frameRect).contentRect
    val bounds  = logicalRect(content.x, content.y, content.width, content.height)
    val labels  = labelCells(List(Label), measure)
    val errors = errorLines(find, ModalWrap.ofContent(content.width, measure)).zipWithIndex.map { (line, offset) =>
      textBox(
        line,
        rowRect(bounds, content.height - errorCount(find, content.width, measure) + offset),
        tone = OverlayTone.Error,
        continuesLine = offset > 0
      )
    }
    val resultRows = math.max(0, content.height - 2 - errors.size)
    plan(
      bounds,
      fieldRow(find, rowRect(bounds, 0), labels, measure) ++
        optionBoxes(find.options, modalBindings, rowRect(bounds, 1), labels, measure) ++
        resultBoxes(find, bounds, resultRows) ++ errors
    )

  private def fieldRow(
    find: Modal.Find,
    row: LogicalPixelRect,
    labels: Int,
    measure: TextMeasure
  ): List[SurfacePaintBox] =
    val count      = countOf(find)
    val countCells = count.fold(0.0)(cellsOf(_, measure) + 1.0).min((row.width - labels).max(0.0))
    val field = inputBox(
      Label,
      find.query.text,
      SurfaceFocusId("find"),
      row.copy(width = row.width - countCells),
      labelCells = labels,
      caret = Some(find.query.caret)
    )
    field :: count.toList.map { text =>
      textBox(
        text,
        row.copy(x = row.x + row.width - countCells, width = countCells),
        segments = List(OverlaySegment(""), OverlaySegment(text, tone = OverlayTone.Muted)),
        layout = SurfacePaintLayout.Split
      ).copy(fieldInUse = true)
    }

  private def countOf(find: Modal.Find): Option[String] =
    val results = resultSet(find)
    Option.when(results.query.nonEmpty && compileError(find).isEmpty)(
      if results.results.nonEmpty then results.selectionSummary
      else find.preview.fold("No matches")(shown => s"Counting… · ${shown.line + 1}:${shown.column + 1}")
    )

  private def resultSet(find: Modal.Find): FindResultSet =
    FindResultSet.normalized(find.query.text, find.results, find.currentIndex, find.capped)

  /** The options side by side from the column the field's text starts in, each with room for its mark, so none moves
    * the next as it is turned on.
    */
  private def optionBoxes(
    options: FindOptions,
    modalBindings: Map[ModalKeyAction, List[HotkeyTrigger]],
    row: LogicalPixelRect,
    labels: Int,
    measure: TextMeasure
  ): List[SurfacePaintBox] =
    val toggles = List(
      ("Case", FindOption.MatchCase, ModalKeyAction.ToggleMatchCase),
      ("Word", FindOption.WholeWord, ModalKeyAction.ToggleWholeWord),
      ("Regex", FindOption.Regex, ModalKeyAction.ToggleRegex)
    )
    val texts = toggles.map { (name, option, action) =>
      val key = modalBindings.getOrElse(action, Nil).headOption.map(_.shown)
      (name, option, key)
    }
    ModalSurfaceComposition
      .sideBySide(
        row,
        labels,
        texts.map((name, _, key) => (CheckMark + name :: key.toList).mkString(" ")),
        measure
      )
      .zip(texts)
      .map {
        case (rect, (name, option, key)) =>
          val on   = options.isOn(option)
          val mark = if on then CheckMark else ""
          val words = OverlaySegment(mark + name, selected = on) ::
            key.toList.map(OverlaySegment(_, selected = on, tone = OverlayTone.Muted))
          textBox(
            OverlaySegment.spelled(words),
            rect,
            selected = on,
            segments = words,
            layout = SurfacePaintLayout.Inline,
            focusId = Some(SurfaceFocusId(s"find-option-${name.toLowerCase}")),
            action = Some(SurfaceAction.ToggleFindOption(option))
          ).copy(semanticLabel = Some(name))
      }

  // A list of one visible row would only repeat the count.
  private def resultBoxes(find: Modal.Find, bounds: LogicalPixelRect, rows: Int): List[SurfacePaintBox] =
    val results = resultSet(find)
    val listed  = if math.min(rows, results.results.size) > 1 then results else FindResultSet.empty
    listed.visibleResults(rows).zipWithIndex.map {
      case ((result, index), offset) =>
        textBox(
          s"${index + 1}. ${result.line + 1}:${result.column + 1}",
          rowRect(bounds, offset + 2),
          selected = index == results.currentIndex,
          focusId = Some(SurfaceFocusId(s"find-result-$index")),
          action = Some(SurfaceAction.SelectFindResult(index))
        )
    }

  private def compileError(find: Modal.Find): Option[String] =
    Option
      .when(find.query.text.nonEmpty)(FindPattern.compile(find.query.text, find.options))
      .flatMap(_.left.toOption)
      .map(error => s"Invalid regex: ${error.message}")

  private def errorLines(find: Modal.Find, wrap: ModalWrap): List[String] =
    compileError(find).toList.flatMap(wrap.lines)

  private def errorCount(find: Modal.Find, width: Int, measure: TextMeasure): Int =
    errorLines(find, ModalWrap.ofContent(width, measure)).size
