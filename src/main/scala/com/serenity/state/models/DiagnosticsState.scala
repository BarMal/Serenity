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
    moveChains: Map[DocumentUri, Vector[DiagnosticsMove]] = Map.empty,
    spellBases: Map[DocumentUri, SpellBase] = Map.empty
):

  /** These diagnostics with `uri`'s replaced by what a server or check just published for it. */
  def published(uri: DocumentUri, found: List[Diagnostic]): DiagnosticsState =
    copy(diagnostics = diagnostics.updated(uri, LineDiagnostics.of(found)))

  /** Each document's latest move. */
  def lastMoves: Map[DocumentUri, DiagnosticsMove] =
    moveChains.view.flatMap((uri, chain) => chain.lastOption.map(uri -> _)).toMap

  /** These diagnostics remembering `move` of `uri`'s: after the moves it follows on from, or alone when the document's
    * diagnostics were written some other way since the last one.
    */
  def recordingMove(uri: DocumentUri, move: DiagnosticsMove): DiagnosticsState =
    val chain = moveChains.getOrElse(uri, Vector.empty)
    val kept =
      if chain.lastOption.exists(_.after eq move.before) then chain.takeRight(DiagnosticsMove.Kept - 1)
      else Vector.empty
    copy(moveChains = moveChains.updated(uri, kept :+ move))

  /** The moves that took `uri`'s diagnostics from `before` to `after`, as one, when every one of them was remembered: a
    * frame can span a key's edit and the publish of its check.
    */
  def moveBetween(uri: DocumentUri, before: LineDiagnostics, after: LineDiagnostics): Option[DiagnosticsMove] =
    moveChains.get(uri).flatMap { chain =>
      val from = chain.indexWhere(_.before eq before)
      val to   = chain.lastIndexWhere(_.after eq after)
      chain
        .lift(from)
        .filter(_ => to >= from)
        .map(first => chain.slice(from + 1, to + 1).foldLeft(first)(_.followedBy(_)))
    }

/** What the last edit did to one document's diagnostics, for whoever compares the lists before and after it: the rows
  * it changed are known without walking either list.
  */
final case class DiagnosticsMove(
    before: LineDiagnostics,
    after: LineDiagnostics,
    lines: Set[Int],
    retouched: Option[Vector[LspRange]] = None,
    shiftedFrom: Option[Int] = None
):

  /** This move and then `later` as one: the lines either names, the first line either shifted from, and the ranges only
    * when both name them.
    *
    * The lines need no carrying through `later`'s edit. Stale ink sits on rows by their index, and a line whose marks
    * this move removed or reshaped is named as it stands. Marks `later` moves down or up with their text are the ones
    * below its edit, which its `shiftedFrom` names whenever any remain there; marks above its edit keep their lines,
    * and the ones it touched are in its own lines.
    */
  def followedBy(later: DiagnosticsMove): DiagnosticsMove =
    DiagnosticsMove(
      before,
      later.after,
      lines ++ later.lines,
      for
        was <- retouched
        now <- later.retouched
      yield was ++ now,
      (shiftedFrom ++ later.shiftedFrom).minOption
    )

object DiagnosticsMove:

  /** How many moves a document's chain remembers: a frame spans a few commits, not many. */
  private[models] val Kept = 8

/** What a document shows when only a spell check put it there: `shown`, the instance its last publish gave it, carried
  * through the edits since, and the text `analysedContent` that publish's analysis read. A check that continued from
  * that analysis need only replace the lines it read again; anything else that wrote the document's diagnostics leaves
  * a different instance, and the next publish rebuilds them whole.
  */
final case class SpellBase(shown: LineDiagnostics, analysedContent: com.serenity.rope.Rope)
