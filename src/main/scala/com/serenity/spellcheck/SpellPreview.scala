package com.serenity.spellcheck

import scala.annotation.tailrec

import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.model.Diagnostic
import com.serenity.rope.Rope
import com.serenity.state.models.*

/** What a check of lines `first` to `last` of `content` found, ahead of the check of the whole document (#3225). */
final case class SpellPreview(uri: DocumentUri, content: Rope, first: Int, last: Int, diagnostics: List[Diagnostic])

/** A document just opened is checked where the writer can see it first: the lines on screen, a screen above and below
  * them, and the caret's line when it is elsewhere. The whole check still runs, and replaces the preview when it is
  * published, since a document with no check behind it is rebuilt whole.
  */
object SpellPreview:

  /** The previews of every document awaiting its first whole check, typed into since or not. A dictionary that failed
    * to load shows its notice only after the whole check, so it previews nothing.
    */
  def of(state: AppState, dictionary: DictionaryContext): List[SpellPreview] =
    if dictionary.failures.nonEmpty then Nil
    else
      state.persisted.buffers.values.toList
        .filter(SpellChecker.awaitsWholeCheck(state, _))
        .flatMap(buffer => previewsOf(buffer, dictionary))

  /** `state` showing each preview still current: its document's text is the very one previewed and has not been checked
    * whole since. Spell marks on the previewed lines are replaced; other sources' marks there are kept.
    */
  def published(state: AppState, previews: List[SpellPreview]): AppState =
    previews.foldLeft(state)(withPreview)

  private def previewsOf(buffer: Buffer, dictionary: DictionaryContext): List[SpellPreview] =
    val content  = buffer.document.content
    val uri      = SpellChecker.diagnosticsUri(buffer)
    val accepted = SpellChecker.remembering(SpellChecker.accepts(_, dictionary))
    windows(buffer).map { (first, last) =>
      val lines = content.linesIteratorFrom(first).take(last - first + 1)
      val found = lines.foldLeft((regionOpening(content, first), List.empty[Diagnostic])) {
        case ((region, acc), (index, text)) =>
          val (next, words) = ProseTokenizer.step(region, text, index)
          (next, SpellChecker.lineDiagnostics(ProseLine(index, text, words), dictionary, accepted).reverse ::: acc)
      }
      SpellPreview(uri, content, first, last, found._2.reverse)
    }

  /** The lines on screen with a screen above and below them, and the caret's line with a screen either side when it is
    * outside those, as ascending line ranges that do not overlap.
    */
  private def windows(buffer: Buffer): List[(Int, Int)] =
    val lastLine                                   = buffer.document.content.newlineCount
    val visible                                    = buffer.viewport.visibleLines.max(1)
    val top                                        = buffer.viewport.topLine
    val caret                                      = buffer.editing.cursors.head.position.line
    def clamped(first: Int, last: Int): (Int, Int) = (first.max(0).min(lastLine), last.max(0).min(lastLine))
    val screen                                     = clamped(top - visible, top + 2 * visible)
    val around = Option.when(caret < screen._1 || caret > screen._2)(clamped(caret - visible, caret + visible))
    merged((screen :: around.toList).sortBy(_._1))

  private def merged(sorted: List[(Int, Int)]): List[(Int, Int)] =
    sorted
      .foldLeft(List.empty[(Int, Int)]) {
        case ((first, last) :: rest, (from, to)) if from <= last + 1 => (first, last.max(to)) :: rest
        case (acc, window)                                           => window :: acc
      }
      .reverse

  /** The region line `line` of `content` opens in, read from the lines before it without looking for words. */
  private def regionOpening(content: Rope, line: Int): ProseRegion =
    @tailrec
    def scan(lines: Iterator[(Int, String)], region: ProseRegion): ProseRegion =
      if !lines.hasNext then region
      else
        val (index, text) = lines.next()
        scan(lines, ProseTokenizer.regionAfter(region, text, index))
    scan(content.linesIteratorFrom(0).take(line), ProseRegion.Prose)

  private def withPreview(state: AppState, preview: SpellPreview): AppState =
    val held = state.runtime.languageService.diagnosticsState
    state.persisted.buffers.values
      .find(buffer =>
        (buffer.document.content eq preview.content) && SpellChecker.diagnosticsUri(buffer) == preview.uri &&
          SpellChecker.awaitsWholeCheck(state, buffer)
      )
      .fold(state) { buffer =>
        val before = held.diagnostics.getOrElse(preview.uri, LineDiagnostics.empty)
        val others = before.all.filter(mark =>
          mark.range.start.line >= preview.first && mark.range.start.line <= preview.last &&
            !SpellChecker.isSpellCheckDiagnostic(mark)
        )
        val spell = SpellChecker.withoutIgnored(buffer, preview.uri, preview.diagnostics, held.spellIgnores)
        val carry = before.replacingLines(preview.first, preview.last, others ++ spell)
        if carry.diagnostics.isEmpty && !held.diagnostics.contains(preview.uri) then state
        else
          val shown = held
            .recordingMove(
              preview.uri,
              DiagnosticsMove(before, carry.diagnostics, carry.lines, Some(carry.retouched))
            )
            .copy(diagnostics =
              if carry.diagnostics.isEmpty then held.diagnostics - preview.uri
              else held.diagnostics.updated(preview.uri, carry.diagnostics)
            )
          state.copy(runtime =
            state.runtime.copy(languageService = state.runtime.languageService.copy(diagnosticsState = shown))
          )
      }
