package com.serenity.ui.layout

import com.serenity.state.models.{Notice, NoticeLevel, NoticePrompt}

/** How the notice strip (#2570 item 9) is laid out, in cells: the level and the message wrapped to the strip's width,
  * then, for a question, its choices side by side with the keys for what to do next on the same row when everything
  * fits and on a row of their own when it does not, and the count of notices queued behind it. Sizing, painting and the
  * hit-test of a click all read the rows from here, so the frame always fits what is painted and a click lands on the
  * choice drawn under it.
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

  // `[ ` and ` ]` round a choice's text, or two spaces each side when it is not the highlighted one: the same width.
  private val ChoicePadding = 4

  // What the distributed row adds between two segments is one cell; a blank segment of two between them makes four.
  private val ItemGap = 4

  final private case class Strip(rows: List[OverlayRow], choices: List[ChoiceSpan])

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
    val inner   = math.max(1, frameWidth - ChromeCells)
    val message = messageRows(notice, display, inner)
    notice.prompt.fold(Strip(message ::: trailingRow(notice, display).toList, Nil)) { prompt =>
      val choiceRows = packed(prompt, inner)
      val trailing   = trailingItems(notice, display)
      val sideBySide = choiceRows match
        case single :: Nil => rowWidth(single) + trailing.map(ItemGap + _.reserved).sum <= inner
        case _             => false
      val choiceViews = choiceRows.zipWithIndex.map { (row, offset) =>
        val tail     = if sideBySide && offset == 0 then trailing.flatMap(item => List(spacer, item.segment)) else Nil
        val segments = row.map(choiceSegment(prompt, _)) ::: tail
        OverlayRow(segments.map(_.text).mkString, segments = segments, layout = OverlayRowLayout.Distributed)
      }
      val spans = choiceRows.zipWithIndex.flatMap { (row, offset) =>
        row.scanLeft(0)((start, choice) => start + choice.width + 1).zip(row).map { (from, choice) =>
          ChoiceSpan(choice.index, message.size + offset, from, choice.width)
        }
      }
      val own = if sideBySide || trailing.isEmpty then Nil else List(inlineRow(trailing.map(_.segment)))
      Strip(message ::: choiceViews ::: own, spans)
    }

  final private case class Choice(index: Int, width: Int)

  private def rowWidth(row: List[Choice]): Int = row.map(_.width).sum + row.size - 1

  /** The choices in rows no wider than `inner`, as many to a row as fit, in order. */
  private def packed(prompt: NoticePrompt, inner: Int): List[List[Choice]] =
    prompt.actions.zipWithIndex
      .map((action, index) => Choice(index, action.length + ChoicePadding))
      .foldLeft(List.empty[List[Choice]]) { (rows, choice) =>
        rows match
          case last :: earlier if rowWidth(last) + 1 + choice.width <= inner => (last :+ choice) :: earlier
          case _                                                             => List(choice) :: rows
      }
      .reverse

  /** `reserved` is the width the item may take, which is more than it takes when the keys are not yet focused: it is
    * what decides whether the item fits beside the choices, so focusing never changes how many rows the strip needs.
    */
  final private case class Trailing(segment: OverlaySegment, reserved: Int)

  /** What follows the choices: the keys for what to do next, then the queue count. */
  private def trailingItems(notice: Notice, display: NoticeDisplay): List[Trailing] =
    val hint = shownHint(notice, display).map { text =>
      Trailing(
        OverlaySegment(text, tone = OverlayTone.Muted, allocatedWidth = Some(text.length)),
        roomForHint(notice).getOrElse(text.length)
      )
    }
    val more = moreText(display.queued).map { text =>
      Trailing(OverlaySegment(text, tone = OverlayTone.Muted, allocatedWidth = Some(text.length)), text.length)
    }
    hint.toList ::: more.toList

  private def spacer: OverlaySegment = OverlaySegment("", allocatedWidth = Some(ItemGap - 2))

  private def choiceSegment(prompt: NoticePrompt, choice: Choice): OverlaySegment =
    val text   = prompt.actions(choice.index)
    val chosen = prompt.highlighted.contains(choice.index)
    OverlaySegment(
      if chosen then s"[ $text ]" else s"  $text  ",
      tone = if chosen then OverlayTone.Accent else OverlayTone.Normal,
      allocatedWidth = Some(choice.width)
    )

  private def inlineRow(segments: List[OverlaySegment]): OverlayRow =
    val separated = segments.flatMap(segment => List(OverlaySegment("  "), segment)).drop(1)
    OverlayRow(separated.map(_.text).mkString, segments = separated)

  private def trailingRow(notice: Notice, display: NoticeDisplay): Option[OverlayRow] =
    val items =
      shownHint(notice, display).map(text => toned(text)).toList ::: moreText(display.queued).map(toned).toList
    Option.when(items.nonEmpty)(inlineRow(items))

  private def toned(text: String): OverlaySegment = OverlaySegment(text, tone = OverlayTone.Muted)

  private def moreText(queued: Int): Option[String] =
    Option.when(queued > 0)(s"+$queued more")

  private def shownHint(notice: Notice, display: NoticeDisplay): Option[String] =
    notice.hint.orElse(notice.prompt.map { _ =>
      if display.focused then PromptHint
      else display.focusKey.fold(UnboundHint)(key => s"$key to answer")
    })

  private def roomForHint(notice: Notice): Option[Int] =
    notice.hint.map(_.length).orElse(notice.prompt.map(_ => PromptHint.length))

  private def messageRows(notice: Notice, display: NoticeDisplay, inner: Int): List[OverlayRow] =
    val label = notice.level.label
    val tone  = if display.focused && notice.prompt.isDefined then OverlayTone.Accent else toneFor(notice.level)
    TextWrapping.wrap(s"$label  ${notice.message}", inner).zipWithIndex.map { (line, index) =>
      if index == 0 && line.startsWith(label) then
        OverlayRow(line, segments = List(OverlaySegment(label, tone = tone), OverlaySegment(line.drop(label.length))))
      else OverlayRow(line)
    }

  private def toneFor(level: NoticeLevel): OverlayTone =
    level match
      case NoticeLevel.Error   => OverlayTone.Error
      case NoticeLevel.Warning => OverlayTone.Accent
      case NoticeLevel.Info    => OverlayTone.Normal
