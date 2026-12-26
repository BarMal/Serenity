package com.serenity.state.models

import com.serenity.lsp.model.{SemanticTokenData, TextChangeDiff}
import com.serenity.rope.{Balance, ChangeSet}

/** Carries a document's semantic tokens across an edit in the commit that makes it, as [[DiagnosticsEditRemap]] carries
  * its diagnostics, so they keep colouring the same characters until the server answers for the new text. Every changed
  * buffer is carried, shown or not: a workspace edit or a replace-all can change a buffer no pane shows.
  */
object SemanticTokensEditRemap:

  /** `next` with the tokens of every buffer whose text differs from its text in `previous` moved with the edit, where
    * the commit left them as they were: tokens the commit itself replaced already describe the new text.
    */
  def carried(previous: AppState, next: AppState): AppState =
    val held = next.runtime.languageService.semanticTokensState
    if held.byUri.isEmpty || (previous.persisted.buffers eq next.persisted.buffers) then next
    else
      val before = previous.runtime.languageService.semanticTokensState.byUri
      val moved = next.persisted.buffers.valuesIterator.foldLeft(held.byUri) { (byUri, buffer) =>
        val carried = for
          was <- previous.persisted.buffers.get(buffer.id)
          if was.document.content ne buffer.document.content
          uri = next.runtime.bufferIndexMemos.uriFor(buffer)
          tokens <- byUri.get(uri)
          if before.get(uri).exists(_ eq tokens)
        yield byUri.updated(uri, through(tokens, was, buffer))
        carried.getOrElse(byUri)
      }
      if moved eq held.byUri then next
      else
        next.copy(runtime =
          next.runtime.copy(languageService =
            next.runtime.languageService.copy(semanticTokensState = held.copy(byUri = moved))
          )
        )

  // The changes are listed last part first, each in the coordinates of the text before the edit, so applying them in
  // that order leaves every later one's positions untouched by the ones before it.
  private def through(tokens: SemanticTokenData, before: Buffer, after: Buffer): SemanticTokenData =
    val change = after.document
      .changeFrom(before.document)
      .getOrElse(ChangeSet.fromDiff(before.document.content, after.document.content)(using Balance.default))
    TextChangeDiff
      .changes(before.document.content, change)
      .filterNot(edit => edit.text.isEmpty && edit.rangeLength == 0)
      .foldLeft(tokens)(_.acceptEdit(_))
