package com.serenity.state.manager

import com.serenity.document.DocumentNavigation
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*

/** What the readout can say about where the caret rests, most useful first (#3225), per the design language's priority
  * table. Prose: the selection's words, then the heading the caret is under, then the misspellings on its line. Code:
  * the selection's lines, then the worst problem on the caret's line, then the function or type it is inside.
  */
object ReadoutItems:

  def ranked(state: AppState): List[ReadoutItem] =
    state.activeBuffer.toList.flatMap { buffer =>
      val cursor = buffer.editing.cursors.head.position
      val diagnostics = state.runtime.languageService.diagnosticsState.diagnostics
        .get(SpellChecker.diagnosticsUri(buffer))
        .fold(List.empty[Diagnostic])(_.all)
        .filter(_.range.start.line == cursor.line)
      val enclosing = DocumentNavigation
        .currentSymbol(PanelSymbolLookup.outlineSymbolsForBuffer(buffer), cursor)
        .map(symbol => ReadoutItem.Enclosing(symbol.name))
      if EditingContext.bufferKind(buffer).isProse then
        selection(state, buffer, prose = true).toList ++ enclosing ++ spelling(buffer, diagnostics)
      else selection(state, buffer, prose = false).toList ++ problem(diagnostics) ++ enclosing
    }

  private def selection(state: AppState, buffer: Buffer, prose: Boolean): Option[ReadoutItem] =
    for
      chosen     <- buffer.primarySelection
      statistics <- state.activeSelectionTextStatistics
    yield
      if prose then ReadoutItem.Selection(statistics.wordCount, statistics.characterCount)
      else
        val lines = math.abs(chosen.focus.line - chosen.anchor.line) + 1
        ReadoutItem.SelectionLines(lines, statistics.characterCount)

  private def spelling(buffer: Buffer, onLine: List[Diagnostic]): Option[ReadoutItem] =
    val words = onLine
      .filter(isMisspelling)
      .sortBy(_.range.start.character)
      .flatMap(diagnostic =>
        buffer.document.content
          .getLine(diagnostic.range.start.line)
          .map(_.slice(diagnostic.range.start.character, diagnostic.range.end.character))
      )
      .filter(_.nonEmpty)
    Option.when(words.nonEmpty)(ReadoutItem.Spelling(words))

  /** The worst problem, an error before a warning, and its first line only. */
  private def problem(onLine: List[Diagnostic]): Option[ReadoutItem] =
    onLine
      .filterNot(isMisspelling)
      .minByOption(diagnostic => diagnostic.severity.fold(Int.MaxValue)(_.code))
      .map(diagnostic =>
        ReadoutItem.Problem(
          diagnostic.severity.getOrElse(DiagnosticSeverity.Information),
          diagnostic.message.linesIterator.nextOption().getOrElse("")
        )
      )

  private def isMisspelling(diagnostic: Diagnostic): Boolean =
    diagnostic.source.contains(SpellChecker.Source) && diagnostic.code.contains(SpellChecker.UnknownWordCode)
