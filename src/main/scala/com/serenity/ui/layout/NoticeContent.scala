package com.serenity.ui.layout

import com.serenity.state.models.{Notice, NoticeLevel, NoticePrompt}

/** How the notice strip (#2570 item 9) is laid out, in cells, on one grid for every kind of notice: a level column on
  * the left, the message beside it (a wrapped line continues in the same column), a question's choices under the
  * message, and the keys for what to do next and the count of notices queued behind it at the right edge. The choices
  * share a row with the keys when everything fits and take a row of their own when it does not. Sizing, painting and
  * the hit-test of a click all read the rows from here, so the frame always fits what is painted and a click lands on
  * the choice drawn under it.
  */
private[serenity] object NoticeContent:

  /** What the notice shows beyond its own text: whether it has focus, the label of the key that focuses it if one is
    * bound, and how many notices wait behind it. Only the last changes the frame's size.
    */
  final case class NoticeDisplay(focused: Boolean, focusKey: Option[String], queued: Int)

  object NoticeDisplay:
    val Unfocused: NoticeDisplay = NoticeDisplay(focused = false, focusKey = Some("F6"), queued = 0)

  /** Where a choice is painted: the row within the strip's content, then the first cell and the cells it takes. */
  final case class ChoiceSpan(index: Int, row: Int, fromCell: Int, cells: Int)

  /** About as wide as a line of prose reads comfortably; a one-line message across 300 columns does not. */
  val MaxFrameWidth: Int = 120

  private val BorderCells = SurfaceFrameLayout.DefaultBorderCells

  // A cell beyond the text, so a GUI frame's text inset never clips the last letter.
  private val ChromeCells = 2 * BorderCells + 1

  private val PromptHint  = "left/right choose, enter confirm, esc dismiss"
  private val UnboundHint = "command palette: Focus Notice"

  // Wide enough for the longest level's label and two cells before the message, so every notice's message starts at
  // the same column.
  private val LevelColumn = NoticeLevel.values.foldLeft(0)((widest, level) => math.max(widest, level.label.length)) + 2

  // `[ ` and ` ]` round a choice's text, or two spaces each side when it is not the highlighted one: the same width.
  private val ChoicePadding = 4

  // What the distributed row adds between two segments is one cell; a blank segment of two between them makes four.
  private val ItemGap = 4

  // The least blank between the message and the keys beside it, so they never read as one line.
  private val MinGap = 2

  final private case class Strip(rows: List[OverlayRow], choices: List[ChoiceSpan])

  final private case class Choice(index: Int, width: Int)

  /** `reserved` is the width the item may take, which is more than it takes when the keys are not yet focused: it is
    * what decides whether the item fits beside the choices, so focusing never changes how many rows the strip needs.
    */
  final private case class Trailing(segment: OverlaySegment, reserved: Int)

  def frameWidth(available: Int): Int =
    math.max(0, math.min(available, MaxFrameWidth))

  def frameHeight(notice: Notice, queued: Int, frameWidth: Int): Int =
    strip(notice, NoticeDisplay(focused = false, focusKey = None, queued), frameWidth).rows.size + 2 * BorderCells

  def resolve(
    notice: Notice,
    frame: LayoutRect,
    display: NoticeDisplay = NoticeDisplay.Unfocused
  ): ResolvedSurfaceContent =
    ResolvedSurfaceContent(rows = strip(notice, display, frame.width).rows)

  /** Index of the choice painted `cell` cells in from the left of the strip's content, on its row `row`. */
  def choiceAt(notice: Notice, queued: Int, frameWidth: Int, row: Int, cell: Int): Option[Int] =
    strip(notice, NoticeDisplay(focused = false, focusKey = None, queued), frameWidth).choices
      .find(span => span.row == row && cell >= span.fromCell && cell < span.fromCell + span.cells)
      .map(_.index)

  private def strip(notice: Notice, display: NoticeDisplay, frameWidth: Int): Strip =
    val inner     = math.max(1, frameWidth - ChromeCells)
    val textWidth = math.max(1, inner - LevelColumn)
    val lines     = TextWrapping.wrap(notice.message, textWidth)
    val first     = lines.headOption.getOrElse("")
    val trailing  = trailingItems(notice, display)
    // The keys and the count go on the message's own row when the message leaves room beside them, so a one-line
    // notice is one line tall; otherwise beside the choices of a question, otherwise on a row of their own.
    val afterMessage = inner - LevelColumn - first.length - 2
    val onMessageRow = trailing.nonEmpty && afterMessage - itemsWidth(trailing.map(_.reserved)) >= MinGap
    val message = messageRows(
      notice,
      display,
      lines,
      textWidth,
      Option.when(onMessageRow)(rightAligned(trailing, afterMessage))
    )
    val beside = if onMessageRow then Nil else trailing
    notice.prompt.fold(Strip(message ::: trailingRow(beside, inner).toList, Nil)) { prompt =>
      val choiceRows = packed(prompt, textWidth)
      val sideBySide = choiceRows match
        case single :: Nil => beside.nonEmpty && fitsBeside(rowWidth(single), beside, textWidth)
        case _             => false
      val choiceViews = choiceRows.zipWithIndex.map { (row, offset) =>
        val segments = row.map(choiceSegment(prompt, _))
        val tail     = if sideBySide && offset == 0 then rightAligned(beside, textWidth - rowWidth(row) - 2) else Nil
        indentedRow(segments ::: tail)
      }
      val spans = choiceRows.zipWithIndex.flatMap { (row, offset) =>
        row.scanLeft(0)((start, choice) => start + choice.width + 1).zip(row).map { (from, choice) =>
          ChoiceSpan(choice.index, message.size + offset, LevelColumn + from, choice.width)
        }
      }
      val own = if sideBySide then Nil else trailingRow(beside, inner).toList
      Strip(message ::: choiceViews ::: own, spans)
    }

  private def rowWidth(row: List[Choice]): Int = row.map(_.width).sum + row.size - 1

  /** Whether the items fit on the row of choices of width `choices`, a cell clear of them either side of the gap. */
  private def fitsBeside(choices: Int, trailing: List[Trailing], room: Int): Boolean =
    choices + 2 + itemsWidth(trailing.map(_.reserved)) <= room

  private def itemsWidth(widths: List[Int]): Int =
    widths.sum + math.max(0, widths.size - 1) * ItemGap

  /** The items at the right end of a row with `room` cells after what is already on it: a blank segment takes up
    * whatever the items leave, so the last of them ends at the row's edge.
    */
  private def rightAligned(trailing: List[Trailing], room: Int): List[OverlaySegment] =
    val items  = trailing.map(_.segment)
    val widths = items.flatMap(_.allocatedWidth)
    val fill   = math.max(0, room - itemsWidth(widths))
    val spaced = items.flatMap(item => List(blank(ItemGap - 2), item)).drop(1)
    blank(fill) :: spaced

  private def blank(cells: Int): OverlaySegment = OverlaySegment("", allocatedWidth = Some(cells))

  /** The choices in rows no wider than `room`, as many to a row as fit, in order. */
  private def packed(prompt: NoticePrompt, room: Int): List[List[Choice]] =
    prompt.actions.zipWithIndex
      .map((action, index) => Choice(index, action.length + ChoicePadding))
      .foldLeft(List.empty[List[Choice]]) { (rows, choice) =>
        rows match
          case last :: earlier if rowWidth(last) + 1 + choice.width <= room => (last :+ choice) :: earlier
          case _                                                            => List(choice) :: rows
      }
      .reverse

  /** What follows the choices: the keys for what to do next, then the queue count. */
  private def trailingItems(notice: Notice, display: NoticeDisplay): List[Trailing] =
    val hint = shownHint(notice, display).map(text => Trailing(muted(text), roomForHint(notice).getOrElse(text.length)))
    val more = moreText(display.queued).map(text => Trailing(muted(text), text.length))
    hint.toList ::: more.toList

  private def muted(text: String): OverlaySegment =
    OverlaySegment(text, tone = OverlayTone.Muted, allocatedWidth = Some(text.length), rightAligned = true)

  /** The items on a row of their own, at its right edge. */
  private def trailingRow(trailing: List[Trailing], inner: Int): Option[OverlayRow] =
    Option.when(trailing.nonEmpty) {
      val segments = rightAligned(trailing, inner - 1)
      OverlayRow(segments.map(_.text).mkString, segments = segments, layout = OverlayRowLayout.Distributed)
    }

  private def choiceSegment(prompt: NoticePrompt, choice: Choice): OverlaySegment =
    val text   = prompt.actions(choice.index)
    val chosen = prompt.highlighted.contains(choice.index)
    OverlaySegment(
      if chosen then s"[ $text ]" else s"  $text  ",
      tone = if chosen then OverlayTone.Accent else OverlayTone.Normal,
      allocatedWidth = Some(choice.width)
    )

  private def moreText(queued: Int): Option[String] =
    Option.when(queued > 0)(s"+$queued more")

  private def shownHint(notice: Notice, display: NoticeDisplay): Option[String] =
    notice.hint.orElse(notice.prompt.map { _ =>
      if display.focused then PromptHint
      else display.focusKey.fold(UnboundHint)(key => s"$key to answer")
    })

  private def roomForHint(notice: Notice): Option[Int] =
    notice.hint.map(_.length).orElse(notice.prompt.map(_ => PromptHint.length))

  /** The level in its column and the first line of the message beside it, with the keys and the count at the right edge
    * when `onRow` has them, then each further line in the message's own column.
    */
  private def messageRows(
    notice: Notice,
    display: NoticeDisplay,
    lines: List[String],
    textWidth: Int,
    onRow: Option[List[OverlaySegment]]
  ): List[OverlayRow] =
    val tone =
      if display.focused && notice.prompt.isDefined then OverlayTone.Accent else OverlayTone.Level(notice.level)
    val first = lines.headOption.getOrElse("")
    val label = OverlaySegment(
      notice.level.label,
      tone = tone,
      allocatedWidth = Some(LevelColumn - 1),
      titleFit = Some(SegmentTitleFit(0, LevelColumn - 1, ""))
    )
    val cells = if onRow.isDefined then first.length else textWidth
    val segments =
      label :: OverlaySegment(
        first,
        allocatedWidth = Some(cells),
        titleFit = Some(SegmentTitleFit(0, cells, ""))
      ) :: onRow.getOrElse(Nil)
    val firstRow = OverlayRow(
      s"${notice.level.label} $first",
      segments = segments,
      layout = OverlayRowLayout.Distributed
    )
    firstRow :: lines.drop(1).map(line => indentedRow(List(textSegment(line, textWidth))))

  private def textSegment(text: String, textWidth: Int): OverlaySegment =
    OverlaySegment(text, allocatedWidth = Some(textWidth), titleFit = Some(SegmentTitleFit(0, textWidth, "")))

  /** A row whose segments start in the message's column, under the level's. */
  private def indentedRow(segments: List[OverlaySegment]): OverlayRow =
    val all = blank(LevelColumn - 1) :: segments
    OverlayRow(all.map(_.text).mkString, segments = all, layout = OverlayRowLayout.Distributed)
