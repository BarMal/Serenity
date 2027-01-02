package com.serenity.spellcheck

import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.model.Diagnostic
import com.serenity.state.models.{AppState, SpellCheckAnalysis, SpellCheckCacheEntry, SpellCheckFingerprint}

/** A check of a document with nothing to continue from, to be read a slice at a time, and what its entry holds besides
  * what the pass finds.
  */
final case class PendingPass(
    pass: WholePass,
    fingerprint: SpellCheckFingerprint,
    loadFailures: List[Diagnostic],
    contentVersion: Long
):
  def entry(analysis: SpellCheckAnalysis): SpellCheckCacheEntry =
    SpellCheckCacheEntry(fingerprint, loadFailures ++ analysis.unknownWords, Some(analysis), Some(contentVersion))

/** What a check of a state needs: the entries ready at once, and the documents to be read whole. Once those are read,
  * the entries are the ones [[SpellChecker.analyzedEntries]] gives.
  */
final case class AnalysisPlan(ready: Map[DocumentUri, SpellCheckCacheEntry], pending: Map[DocumentUri, PendingPass])

object AnalysisPlan:

  /** `inProgress` holds passes an earlier check left partway: each carries on when it read against the same dictionary
    * and its document was edited only past where it reached.
    */
  def of(state: AppState, dictionary: DictionarySnapshot, inProgress: Map[DocumentUri, WholePass]): AnalysisPlan =
    val cached     = state.runtime.languageService.diagnosticsState.spellCheckCache
    val spellCheck = state.persisted.config.languageToolsConfig.spellCheck
    val context    = dictionary.context
    val checking   = spellCheck.normalized.enabled && context.missingDictionary.isEmpty
    state.persisted.buffers.values
      .filter(buffer => SpellChecker.shouldCheck(buffer, state.persisted.config))
      .foldLeft(AnalysisPlan(Map.empty, Map.empty)) { (plan, buffer) =>
        val uri         = SpellChecker.diagnosticsUri(buffer)
        val fingerprint = SpellCheckFingerprint.from(buffer, spellCheck, dictionary.fingerprints)
        val previous    = cached.get(uri)
        val continuable = previous
          .filter(_.fingerprint.sameDictionaryAndConfig(fingerprint))
          .flatMap(_.analysis)
          .exists(_.dictionary eq context)
        previous.filter(_.fingerprint == fingerprint) match
          case Some(current) => plan.copy(ready = plan.ready.updated(uri, current))
          case None if checking && !continuable =>
            val content = buffer.document.content
            val pass = inProgress
              .get(uri)
              .filter(_.readsWith(context))
              .flatMap(_.resumedOn(content))
              .getOrElse(WholePass.start(content, context))
            val loadFailures = SpellChecker.dictionaryLoadDiagnostics(context.failures)
            plan.copy(pending =
              plan.pending.updated(uri, PendingPass(pass, fingerprint, loadFailures, buffer.document.contentVersion))
            )
          case None =>
            plan.copy(ready =
              plan.ready.updated(uri, SpellChecker.analyzedEntry(buffer, spellCheck, fingerprint, previous, context))
            )
      }
