package com.serenity.config

import scala.concurrent.duration.{FiniteDuration, MILLISECONDS}

import com.serenity.state.models.IndentationSettings
import com.serenity.ui.color.RenderColor
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.theme.{DropCapColour, DropCapGap}

final case class PreferredWindowSize(width: Int, height: Int):
  def normalized: PreferredWindowSize =
    PreferredWindowSize(width.max(PreferredWindowSize.MinWidth), height.max(PreferredWindowSize.MinHeight))

object PreferredWindowSize:
  val MinWidth: Int  = 400
  val MinHeight: Int = 300

  /** The size of the window when the config states none. */
  val Default: PreferredWindowSize = PreferredWindowSize(1024, 768)

final case class WindowConfig(
    chromeMode: WindowChromeMode = WindowChromeMode.Auto,
    preferredSize: Option[PreferredWindowSize] = None
):

  def normalized: WindowConfig =
    copy(preferredSize = preferredSize.map(_.normalized))

final case class CursorColorConfig(
    active: Option[RenderColor] = None,
    inactive: Option[RenderColor] = None
):
  def activeOr(default: RenderColor): RenderColor =
    active.getOrElse(default)

  def inactiveOr(activeColor: RenderColor): RenderColor =
    inactive.getOrElse(activeColor)

/** `blinkTimeoutMillis` is how long a focused caret keeps blinking without input before it holds solid, so an idle
  * editor stops waking to redraw it (#1883, after GTK's `gtk-cursor-blink-timeout`); 0 blinks for as long as the window
  * stays focused.
  */
final case class CursorConfig(
    mode: CursorMode = CursorMode.Blink,
    colors: CursorColorConfig = CursorColorConfig(),
    blinkTimeoutMillis: Long = 10000L
)

final case class EditorConfig(
    fontConfig: FontConfig = FontConfig(),
    minimumPaneWidth: Int = 50,
    indentation: IndentationSettings = IndentationSettings.Default,
    find: FindConfig = FindConfig()
):

  def normalized: EditorConfig =
    copy(minimumPaneWidth = math.max(1, minimumPaneWidth), indentation = indentation.normalized, find = find.normalized)

/** Find as you type: `liveSearch` looks for matches while the query is typed, the view following the nearest; every
  * match is looked for once typing has paused `settleDelayMillis`. Off, find searches when Enter is pressed.
  */
final case class FindConfig(liveSearch: Boolean = true, settleDelayMillis: Long = 250L):
  def normalized: FindConfig = copy(settleDelayMillis = settleDelayMillis.max(0L))

  def settleDelay: FiniteDuration = FiniteDuration(settleDelayMillis.max(0L), MILLISECONDS)

final case class DocumentConfig(
    markdownViewMode: MarkdownViewMode = MarkdownViewMode.Source,
    defaultMode: DefaultDocumentMode = DefaultDocumentMode.PlainText,
    // A target word count for the active document, or for a book that sets no goal of its own; `None` means no goal is
    // set. Progress is shown by the `StatusSegment.WordGoal` status-line segment.
    wordGoal: Option[Int] = None,
    // How the `StatusSegment.WordsToday` segment counts, and when its day starts (#3225). The day's tally itself lives
    // in the session (`Persisted.writingDays`), not here.
    wordsToday: WordsTodayCount = WordsTodayCount.Net,
    dayStart: DayStartMode = DayStartMode.Midnight,
    dayStartIdleHours: Int = 4,
    // Gates the multi-line drop cap paragraph role (issue: "Drop caps"). When false, a paragraph already tagged
    // ParagraphRole.DropCap keeps that role in the document (no data loss), but rendering/layout treats it as plain
    // Body -- see RichTextStyling/TextLayoutSnapshot's drop-cap gating.
    dropCapsEnabled: Boolean = true,
    // Who new comments and replies are written as; `None` means the operating system's user name (`CommentAuthor`).
    commentAuthor: Option[String] = None,
    // Whether a chapter note's overview is painted, faded, under an empty chapter when a session starts; the
    // Toggle Chapter Ghosts command flips it for the session.
    chapterGhosts: Boolean = true,
    // How long edits must pause before the whole-document spell-check analysis and the outline re-parse run. Longer
    // waits spend less CPU while typing at the price of staler squiggles and outline.
    analysisDebounceMillis: Long = 150L,
    outlineDebounceMillis: Long = 150L,
    // The room between a drop cap's glyph and the text beside it, in em of the body font. It moves the rows that wrap
    // beside the glyph, so it is part of layout; the colour below only repaints the glyph.
    dropCapGapEm: Float = DropCapGap.Default,
    dropCapColour: DropCapColour = DropCapColour.Accent,
    // Live preview on a cell grid reveals markers only on the caret's line, which then changes width as the caret moves,
    // so a terminal shows every marker in live preview unless this is set.
    markdownLiveInTerminal: Boolean = false
)

final case class AppModeConfig(
    mode: AppMode = AppMode.Code,
    showAllSettingsRegardlessOfMode: Boolean = false
)
