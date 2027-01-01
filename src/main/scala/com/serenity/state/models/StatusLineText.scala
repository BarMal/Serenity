package com.serenity.state.models

import java.text.NumberFormat
import java.util.Locale

import cats.syntax.all.*
import com.serenity.config.{AppMode, StatusSegment}
import com.serenity.lsp.config.LanguageId
import com.serenity.text.TextStatistics
import com.serenity.ui.layout.DisplayColumn

/** Renders the configured status segments for the active buffer into the one line both placements show. */
object StatusLineText:

  val Separator: String = " | "

  val SafeModeLabel: String = "Safe mode"

  def render(state: AppState, segments: List[StatusSegment]): Option[String] =
    Option
      .when(segments.nonEmpty)(state.activeBuffer.map(buffer => segments.map(segment(state, buffer, _))))
      .flatten
      .map(_.mkString(Separator))

  private def segment(state: AppState, buffer: Buffer, segment: StatusSegment): String =
    segment match
      case StatusSegment.Position =>
        val cursor  = buffer.editing.cursorPositions.headOption.getOrElse(CursorPosition(0, 0))
        val tabSize = buffer.effectiveIndentation(state.persisted.config.indentation).tabSize
        val line    = buffer.document.content.getLine(cursor.line).getOrElse("")
        s"Line ${cursor.line + 1}, Col ${DisplayColumn.of(line, cursor.column, tabSize) + 1}"
      case StatusSegment.Title =>
        buffer.document.filePath.flatMap(path => Option(path.getFileName).map(_.toString)).getOrElse("Unsaved")
      case StatusSegment.Language =>
        buffer.document.language.fold("Plain Text")(language => languageStatus(state, buffer, language))
      case StatusSegment.Mode =>
        state.editingContext.mode match
          case AppMode.Code  => "Code"
          case AppMode.Prose => "Prose"
      case StatusSegment.WordCount =>
        val total = TextStatistics.of(buffer.document.content)
        state.activeSelectionTextStatistics match
          case Some(selection) => s"${selection.wordCount} of ${total.wordCount} words selected"
          case None            => s"${total.wordCount} words"
      case StatusSegment.CharCount =>
        s"${TextStatistics.of(buffer.document.content).characterCount} chars"
      case StatusSegment.ReadingTime =>
        s"~${TextStatistics.of(buffer.document.content).readingTimeMinutes} min read"
      case StatusSegment.WordGoal =>
        BookProgress.of(state).fold(documentGoal(state, buffer))(bookGoal(state, _))
      case StatusSegment.WordsToday  => wordsToday(state)
      case StatusSegment.LineEnding  => lineEnding(buffer.document)
      case StatusSegment.Indentation => buffer.effectiveIndentation(state.persisted.config.indentation).statusLabel

  private def documentGoal(state: AppState, buffer: Buffer): String =
    state.persisted.config.documentConfig.wordGoal match
      case None => "No word goal set"
      case Some(goal) =>
        val total = TextStatistics.of(buffer.document.content).wordCount
        s"$total / $goal words (${percentOf(total, goal)}%)"

  /** The whole book against its own goal, or the configured one when its conf sets none. */
  private def bookGoal(state: AppState, book: BookProgress): String =
    val words = grouped(book.words)
    val progress = book.goal.orElse(state.persisted.config.documentConfig.wordGoal) match
      case None       => s"$words words in the book, no goal set"
      case Some(goal) => s"$words / ${grouped(goal)} words (${percentOf(book.words, goal)}%)"
    book.uncounted match
      case 0 => progress
      case 1 => s"$progress, 1 file not counted"
      case n => s"$progress, $n files not counted"

  // Grouped as the outline's counts are (`WordCountLabel`, a layer above this one), the same in every locale.
  private def grouped(words: Int): String = NumberFormat.getIntegerInstance(Locale.ROOT).format(words.toLong)

  private def wordsToday(state: AppState): String =
    WritingDays.today(state) match
      case None => "Save to count today's words"
      case Some(words) =>
        val signed = if words < 0 then s"-${grouped(-words)}" else s"+${grouped(words)}"
        state.runtime.bookOutline
          .filter(_ => BookProgress.of(state).isDefined)
          .flatMap(_.dailyGoal)
          .fold(s"$signed today")(goal => s"$signed / ${grouped(goal)} today")

  private def percentOf(words: Int, goal: Int): Int = if goal <= 0 then 0 else math.min(100, words * 100 / goal)

  private def lineEnding(document: Document): String =
    val label = document.lineEnding.label
    if document.mixedLineEndings.isDefined then s"$label (file was mixed)" else label

  /** The language name followed by what its server is doing right now, such as `Scala (Indexing workspace 40%)`, or by
    * a note that nothing colours it.
    */
  private def languageStatus(state: AppState, buffer: Buffer, language: LanguageId): String =
    state.runtime.languageService.progress
      .get(language)
      .flatMap(_.headOption)
      .map(_.display)
      .orElse(MissingHighlighting.language(state, buffer).as(MissingHighlighting.StatusNote))
      .fold(language.displayName)(note => s"${language.displayName} ($note)")
