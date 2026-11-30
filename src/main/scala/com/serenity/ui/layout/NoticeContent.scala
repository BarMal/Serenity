package com.serenity.ui.layout

import com.serenity.state.models.{Notice, NoticeLevel}

/** How a corner notice (#1717) is laid out: its level as a header, the message wrapped at word boundaries, the actions
  * of a question one to a row with the highlighted one marked, and the keys for what to do next as a muted footer.
  * Sizing and painting both read these rows, so the frame always fits them.
  */
private[serenity] object NoticeContent:

  /** What the notice shows about the keyboard: whether it has focus, and the label of the key that focuses it, if one
    * is bound. Sizing never reads it, so the frame is the same size either way.
    */
  final case class FocusDisplay(focused: Boolean, focusKey: Option[String])

  object FocusDisplay:
    val Unfocused: FocusDisplay = FocusDisplay(focused = false, focusKey = Some("F6"))

  /** Wide enough for a file name and a cause on one line, narrow enough to stay clear of the text being worked on. */
  val MaxFrameWidth: Int = 60

  private val BorderCells = SurfaceFrameLayout.DefaultBorderCells

  // A cell beyond the text, so a GUI frame's text inset never clips the last letter.
  private val ChromeCells = 2 * BorderCells + 1

  private val PromptHint = "left/right choose, enter confirm, esc dismiss"

  def frameWidth(notice: Notice, available: Int): Int =
    val longest = (notice.level.label :: notice.message :: footerText(notice).toList ::: actionTexts(notice))
      .map(_.length)
      .foldLeft(0)((widest, length) => math.max(widest, length))
    math.max(0, math.min(math.min(available, MaxFrameWidth), longest + ChromeCells))

  def frameHeight(notice: Notice, frameWidth: Int): Int =
    1 + messageLines(notice, frameWidth).size + actionTexts(notice).size + footerText(notice).size + 2 * BorderCells

  def resolve(
    notice: Notice,
    frame: LayoutRect,
    display: FocusDisplay = FocusDisplay.Unfocused
  ): ResolvedSurfaceContent =
    val level = if display.focused && notice.prompt.isDefined then OverlayTone.Accent else toneFor(notice.level)
    ResolvedSurfaceContent(
      header = Some(toned(notice.level.label, level)),
      rows = messageLines(notice, frame.width).map(OverlayRow(_)) ::: actionRows(notice),
      footer = displayedFooter(notice, display).map(toned(_, OverlayTone.Muted))
    )

  /** Index of the action painted on the row `rowInContent` rows below the top of the content, header included. */
  def actionAtRow(notice: Notice, frameWidth: Int, rowInContent: Int): Option[Int] =
    val first = 1 + messageLines(notice, frameWidth).size
    notice.prompt.map(_.actions.size).flatMap { count =>
      Option.when(rowInContent >= first && rowInContent < first + count)(rowInContent - first)
    }

  /** Whether the row `rowInContent` is the header or a line of the message, as opposed to an action or the footer. */
  def isMessageRow(notice: Notice, frameWidth: Int, rowInContent: Int): Boolean =
    rowInContent >= 0 && rowInContent < 1 + messageLines(notice, frameWidth).size

  private def displayedFooter(notice: Notice, display: FocusDisplay): Option[String] =
    notice.hint.orElse(notice.prompt.map { _ =>
      if display.focused then PromptHint
      else display.focusKey.fold(UnboundHint)(key => s"$key to answer")
    })

  private val UnboundHint = "command palette: Focus Notice"

  private def footerText(notice: Notice): Option[String] =
    notice.hint.orElse(notice.prompt.map(_ => PromptHint))

  private def actionTexts(notice: Notice): List[String] =
    notice.prompt.toList.flatMap(_.actions.map(action => s"  $action"))

  private def actionRows(notice: Notice): List[OverlayRow] =
    notice.prompt.toList.flatMap { prompt =>
      prompt.actions.zipWithIndex.map { (action, index) =>
        val chosen = prompt.highlighted.contains(index)
        OverlayRow(s"${if chosen then ">" else " "} $action", selected = chosen)
      }
    }

  private def toned(text: String, tone: OverlayTone): OverlayRow =
    OverlayRow(text, segments = List(OverlaySegment(text, tone = tone)))

  private def toneFor(level: NoticeLevel): OverlayTone =
    level match
      case NoticeLevel.Error   => OverlayTone.Error
      case NoticeLevel.Warning => OverlayTone.Accent
      case NoticeLevel.Info    => OverlayTone.Normal

  private def messageLines(notice: Notice, frameWidth: Int): List[String] =
    TextWrapping.wrap(notice.message, math.max(1, frameWidth - ChromeCells))
