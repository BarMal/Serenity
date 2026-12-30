package com.serenity.state.models

import com.serenity.config.{StatusSegment, UnhighlightedCode}
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.SemanticToken

/** Says that code has no syntax colours because its language has no server to give them: drawn plain, it would
  * otherwise look the same as a server that is broken.
  */
object MissingHighlighting:

  val StatusNote: String = "no highlighting"

  /** The language `buffer` goes uncoloured in although the reader asked for colours. Markdown is never one: the editor
    * styles it itself.
    */
  def language(state: AppState, buffer: Buffer): Option[LanguageId] =
    if !state.syntaxHighlightingEnabled then None
    else
      buffer.document.language.filter { language =>
        language != LanguageId.Markdown &&
        state.runtime.languageService.semanticTokensState.unavailableUris
          .contains(state.runtime.bufferIndexMemos.uriFor(buffer))
      }

  /** The tokens to draw `line` with, or `None` for the muted "unavailable" style. Code still waiting for its server's
    * answer is never muted, or every file would flash that style as it opens.
    */
  def lineTokens(
    availability: SemanticTokensAvailability,
    line: Int,
    unhighlighted: UnhighlightedCode
  ): Option[List[SemanticToken]] =
    availability match
      case SemanticTokensAvailability.Available(tokens) => Some(tokens.onLine(line))
      case SemanticTokensAvailability.Unavailable if unhighlighted == UnhighlightedCode.Muted => None
      case SemanticTokensAvailability.Pending | SemanticTokensAvailability.Unavailable        => Some(Nil)

  /** What to say about the open document while neither the status line nor muted code says it. */
  def notice(state: AppState): Option[Notice] =
    val config = state.persisted.config
    if config.languageToolsConfig.unhighlightedCode == UnhighlightedCode.Muted || statusLineNamesLanguage(state) then
      None
    else
      state.activeBuffer
        .flatMap(language(state, _))
        .map(language => Notice(NoticeLevel.Info, s"${language.displayName}: $StatusNote, plain text shown"))

  private def statusLineNamesLanguage(state: AppState): Boolean =
    val statusLine = state.chrome.statusLine
    statusLine.isShown && statusLine.segments.contains(StatusSegment.Language)
