package com.serenity.ui.layout

import com.serenity.state.models.{Notice, NoticeLevel}

/** How a corner notice (#1717) is laid out: its level as a header, the message wrapped at word boundaries, the actions
  * of a question one to a row with the highlighted one marked, and the keys for what to do next as a muted footer.
  * Sizing and painting both read these rows, so the frame always fits them.
  */
private[layout] object NoticeContent:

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

  /** A frame wider than a corner notice ever is can only be a strip (prototype): rows of text, then one of choices. */
  private def isStrip(frameWidth: Int): Boolean = frameWidth > MaxFrameWidth

  def stripHeight(notice: Notice, width: Int): Int =
    stripRows(notice, width, focused = false).size + 2 * BorderCells

  private def stripRows(notice: Notice, frameWidth: Int, focused: Boolean): List[OverlayRow] =
    val inner = math.max(1, frameWidth - ChromeCells)
    val label = notice.level.label
    val tone  = if focused && notice.prompt.isDefined then OverlayTone.Accent else toneFor(notice.level)
    val messageRows = TextWrapping.wrap(s"$label  ${notice.message}", inner).zipWithIndex.map { (line, index) =>
      if index == 0 && line.startsWith(label) then
        OverlayRow(line, segments = List(OverlaySegment(label, tone = tone), OverlaySegment(line.drop(label.length))))
      else OverlayRow(line)
    }
    val choiceRows = notice.prompt.toList.flatMap { prompt =>
      val actions = prompt.actions.zipWithIndex.map { (action, index) =>
        val chosen = prompt.highlighted.contains(index)
        OverlaySegment(
          if chosen then s"[ $action ]" else s"  $action  ",
          tone = if chosen then OverlayTone.Accent else OverlayTone.Normal
        )
      }
      val hint    = if focused then PromptHint else "F6 to answer"
      val hintSeg = OverlaySegment(hint, tone = OverlayTone.Muted)
      val gap     = OverlaySegment("    ")
      if actions.map(_.text.length).sum + gap.text.length + hint.length <= inner then
        val segments = actions ::: List(gap, hintSeg)
        List(OverlayRow(segments.map(_.text).mkString, segments = segments))
      else List(OverlayRow(actions.map(_.text).mkString, segments = actions), toned(hint, OverlayTone.Muted))
    }
    val hintRows = notice.hint.filter(_ => notice.prompt.isEmpty).toList.map(toned(_, OverlayTone.Muted))
    messageRows ::: choiceRows ::: hintRows

  def resolve(notice: Notice, frame: LayoutRect, focused: Boolean = false): ResolvedSurfaceContent =
    if isStrip(frame.width) then ResolvedSurfaceContent(rows = stripRows(notice, frame.width, focused))
    else resolveCorner(notice, frame)

  private def resolveCorner(notice: Notice, frame: LayoutRect): ResolvedSurfaceContent =
    ResolvedSurfaceContent(
      header = Some(toned(notice.level.label, toneFor(notice.level))),
      rows = messageLines(notice, frame.width).map(OverlayRow(_)) ::: actionRows(notice),
      footer = footerText(notice).map(toned(_, OverlayTone.Muted))
    )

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
