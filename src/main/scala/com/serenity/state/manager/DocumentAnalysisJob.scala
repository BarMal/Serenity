package com.serenity.state.manager

import cats.effect.IO
import com.serenity.diagnostics.Trace
import com.serenity.spellcheck.{DictionarySnapshot, SpellChecker, SpellPreview}
import com.serenity.state.models.AppState
import org.typelevel.log4cats.Logger

/** Checks the open documents against the held dictionary and posts what it found. A document awaiting its first check
  * has the lines the writer can see posted first, before the whole of it is read (#3225).
  */
final private[manager] class DocumentAnalysisJob(
    currentState: IO[AppState],
    heldDictionary: HeldDictionary,
    postResult: EffectResult => IO[Unit],
    announceMissingDictionary: Option[String] => IO[Unit],
    forgetInputs: IO[Unit],
    shutdownRequested: IO[Boolean],
    logger: Logger[IO]
):

  def run: IO[Unit] =
    // Once shutdown is asked for, a job with no debounce left would start while persistence drains (#3225).
    shutdownRequested.ifM(IO.unit, analyseDocuments)

  private def analyseDocuments: IO[Unit] =
    Trace
      .timed("analysis.documentAnalysisJob") {
        currentState.flatMap { snapshot =>
          val spellCheckConfig = snapshot.persisted.config.languageToolsConfig.spellCheck
          // With nothing to check the result needs no dictionary, so it is not parsed until there is (#2422).
          if !SpellChecker.needsDictionary(snapshot) then
            postResult(
              EffectResult.DocumentAnalysisCompleted(
                SpellChecker.analyzedEntries(snapshot, DictionarySnapshot.unloaded),
                Map.empty,
                Nil
              )
            )
          else
            heldDictionary.snapshotFor(spellCheckConfig).flatMap { dictionary =>
              postPreviews(snapshot, dictionary) >> IO.defer {
                val expected = SpellChecker.analysisFingerprints(snapshot, dictionary.fingerprints)
                val analyzed = SpellChecker.analyzedEntries(snapshot, dictionary)
                announceMissingDictionary(
                  Option
                    .when(spellCheckConfig.enabled && hasProseToCheck(snapshot))(dictionary.context.missingDictionary)
                    .flatten
                ) >>
                  postResult(EffectResult.DocumentAnalysisCompleted(analyzed, expected, dictionary.fingerprints)) >>
                  // Idle time after the result is published, so the first request for corrections does not pay for it.
                  detachedBlocking(dictionary.context.stems.foreach(_.prepareSuggestions()))
              }
            }
        }
      }(using logger)
      .handleErrorWith(error => forgetInputs >> logger.error(error)("[ANALYSIS] Document analysis refresh failed"))

  private def postPreviews(snapshot: AppState, dictionary: DictionarySnapshot): IO[Unit] =
    SpellPreview.of(snapshot, dictionary.context) match
      case Nil      => IO.unit
      case previews => postResult(EffectResult.SpellPreviewed(previews))

  /** Work that cannot be interrupted runs on its own fiber, so only the wait for it is cancelled (see
    * [[HeldDictionary]]).
    */
  private def detachedBlocking[A](work: => A): IO[A] = IO.blocking(work).start.flatMap(_.joinWithNever)

  private def hasProseToCheck(state: AppState): Boolean =
    state.persisted.buffers.values.exists(buffer => buffer.usesTextFont && buffer.document.content.weight > 0)
