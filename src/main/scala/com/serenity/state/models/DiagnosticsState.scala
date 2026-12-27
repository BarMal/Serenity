package com.serenity.state.models

import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.model.{Diagnostic, LspRange}

/** LSP diagnostics and the spell-check cache derived from them share a single production write site. Keyed by
  * [[DocumentUri]] (issue #1693), the same document identifier the LSP client layer uses, rather than a bare `String` a
  * caller could accidentally cross with some other kind of string key.
  */
final case class DiagnosticsState(
    diagnostics: Map[DocumentUri, LineDiagnostics] = Map.empty,
    spellCheckCache: Map[DocumentUri, SpellCheckCacheEntry] = Map.empty,
    spellIgnores: SpellIgnores = SpellIgnores.empty,
    lastMoves: Map[DocumentUri, DiagnosticsMove] = Map.empty,
    spellBases: Map[DocumentUri, SpellBase] = Map.empty
):

  /** These diagnostics with `uri`'s replaced by what a server or check just published for it. */
  def published(uri: DocumentUri, found: List[Diagnostic]): DiagnosticsState =
    copy(diagnostics = diagnostics.updated(uri, LineDiagnostics.of(found)))

/** What the last edit did to one document's diagnostics, for whoever compares the lists before and after it: the rows
  * it changed are known without walking either list.
  */
final case class DiagnosticsMove(
    before: LineDiagnostics,
    after: LineDiagnostics,
    lines: Set[Int],
    retouched: Option[Vector[LspRange]] = None,
    shiftedFrom: Option[Int] = None
)

/** What a document shows when only a spell check put it there: `shown`, the instance its last publish gave it, carried
  * through the edits since, and the text `analysedContent` that publish's analysis read. A check that continued from
  * that analysis need only replace the lines it read again; anything else that wrote the document's diagnostics leaves
  * a different instance, and the next publish rebuilds them whole.
  */
final case class SpellBase(shown: LineDiagnostics, analysedContent: com.serenity.rope.Rope)
