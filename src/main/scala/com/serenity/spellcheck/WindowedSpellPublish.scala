package com.serenity.spellcheck

import com.serenity.lsp.model.Diagnostic
import com.serenity.rope.{ChangeSet, Rope}
import com.serenity.state.models.{
  DiagnosticsEditRemap,
  LineDiagnostics,
  SpellBase,
  SpellCheckAnalysis,
  SpellCheckCacheEntry,
  SpellCheckReread
}

/** Publishing a check's result by replacing only the lines its analysis read again, when what a document shows is still
  * the last publish (`base`) carried through the edits since and the analysis continued from that publish's. The other
  * lines already show what the whole result would, so only the read lines, widened by any edit made since the check,
  * are rebuilt.
  */
private[spellcheck] object WindowedSpellPublish:

  /** `shown` with `entry`'s result published into it, or `None` when it must be published whole. `sinceCheck` is the
    * edit made since the checked text, `None` when the text is the one checked, and is only read when that is not so.
    */
  def published(
    shown: LineDiagnostics,
    base: SpellBase,
    entry: SpellCheckCacheEntry,
    sinceCheck: => Option[Option[Edit]]
  ): Option[LineDiagnostics.Carry] =
    for
      analysis <- entry.analysis
      if onlyWords(entry, analysis)
      edit <- sinceCheck
      carry <-
        if analysis.content eq base.analysedContent then Some(LineDiagnostics.Carry(shown, Set.empty, 0))
        else analysis.reread.filter(_.priorContent eq base.analysedContent).map(replaced(shown, analysis, _, edit))
    yield carry

  /** An edit since the check: `change` turned the checked text `before` into `after`. */
  final case class Edit(change: ChangeSet, before: Rope, after: Rope)

  /** Whether `entry` shows its analysis's words and nothing else, such as a dictionary that failed to load. */
  def onlyWords(entry: SpellCheckCacheEntry, analysis: SpellCheckAnalysis): Boolean =
    (entry.diagnostics eq analysis.unknownWords) ||
      entry.diagnostics.headOption.forall(first => analysis.unknownWords.headOption.exists(_ eq first))

  private def replaced(
    shown: LineDiagnostics,
    analysis: SpellCheckAnalysis,
    reread: SpellCheckReread,
    edit: Option[Edit]
  ): LineDiagnostics.Carry =
    val read = Option.when(reread.firstLine < reread.untilLine)((reread.firstLine, reread.untilLine - 1))
    val edited = for
      Edit(change, before, after) <- edit
      (from, to)                  <- change.oldEnvelope
    yield (
      before.offsetToLineColumn(from)._1,
      before.offsetToLineColumn(to)._1,
      after.newlineCount - before.newlineCount
    )
    val region = (read, edited) match
      case (Some((first, last)), Some((start, end, shift))) => Some((first.min(start), last.max(end), shift))
      case (Some((first, last)), None)                      => Some((first, last, 0))
      case (None, Some((start, end, shift)))                => Some((start, end, shift))
      case (None, None)                                     => None
    region.fold(LineDiagnostics.Carry(shown, Set.empty, 0)) { (first, last, shift) =>
      val found = analysis.unknownWords.iterator
        .dropWhile(lineOf(_) < first)
        .takeWhile(lineOf(_) <= last)
        .toList
      val moved = edit.fold(found)(e => DiagnosticsEditRemap.through(found, e.change, e.before, e.after))
      shown.replacingLines(first, last + shift, moved)
    }

  private def lineOf(diagnostic: Diagnostic): Int = diagnostic.range.start.line
end WindowedSpellPublish
