package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.serenity.diagnostics.Trace
import com.serenity.lsp.client.DocumentUri
import com.serenity.spellcheck.{AnalysisPlan, DictionarySnapshot, SpellChecker, SpellPreview, WholePass}
import com.serenity.state.models.{AppState, SpellCheckAnalysis, SpellCheckCacheEntry, TypingActivity}
import org.typelevel.log4cats.Logger

/** Checks the open documents against the held dictionary and posts what it found. A document awaiting its first check
  * has the lines the writer can see posted first, before the whole of it is read (#3225).
  *
  * A document with nothing to continue from is read whole a slice at a time, each slice waiting until
  * [[DocumentAnalysisJob.GiveWayAfterKey]] has passed since the last typed key, so a key and its frame never share the
  * machine with the check. Built once per state manager, the job keeps what a cancelled run read for the next to carry
  * on from.
  */
final private[manager] class DocumentAnalysisJob(
    currentState: IO[AppState],
    heldDictionary: HeldDictionary,
    posting: AnalysisPosting,
    announceMissingDictionary: Option[String] => IO[Unit],
    forgetInputs: IO[Unit],
    shutdownRequested: IO[Boolean],
    logger: Logger[IO],
    sliceBudget: FiniteDuration = DocumentAnalysisJob.SliceBudget,
    beforeSlice: IO[Unit] = IO.unit
):

  private val passes = Ref.unsafe[IO, Map[DocumentUri, WholePass]](Map.empty)

  /** The line a pass left partway for `uri` reads next. */
  private[manager] def passInProgress(uri: DocumentUri): IO[Option[Int]] = passes.get.map(_.get(uri).map(_.nextLine))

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
            posting.post(
              EffectResult.DocumentAnalysisCompleted(
                SpellChecker.analyzedEntries(snapshot, DictionarySnapshot.unloaded),
                Map.empty,
                Nil
              )
            )
          else
            heldDictionary.snapshotFor(spellCheckConfig).flatMap { dictionary =>
              postPreviews(snapshot, dictionary) >> passes.get
                .flatMap(inProgress => IO(AnalysisPlan.of(snapshot, dictionary, inProgress)))
                .flatMap(finished)
                .flatMap { analyzed =>
                  val expected = SpellChecker.analysisFingerprints(snapshot, dictionary.fingerprints)
                  announceMissingDictionary(
                    Option
                      .when(spellCheckConfig.enabled && hasProseToCheck(snapshot))(dictionary.context.missingDictionary)
                      .flatten
                  ) >>
                    posting.post(EffectResult.DocumentAnalysisCompleted(analyzed, expected, dictionary.fingerprints)) >>
                    // Idle time after the result is published, so the first request for corrections does not pay for it.
                    detachedBlocking(dictionary.context.stems.foreach(_.prepareSuggestions()))
                }
            }
        }
      }(using logger)
      .handleErrorWith(error => forgetInputs >> logger.error(error)("[ANALYSIS] Document analysis refresh failed"))

  /** The plan's entries, its whole passes read to the end. Passes for documents no longer checked are dropped. */
  private def finished(plan: AnalysisPlan): IO[Map[DocumentUri, SpellCheckCacheEntry]] =
    passes.update(_.view.filterKeys(plan.pending.contains).toMap) >>
      plan.pending.toList
        .traverse((uri, pending) => readToEnd(uri, pending.pass).map(uri -> pending.entry(_)))
        .map(plan.ready ++ _)

  private def readToEnd(uri: DocumentUri, pass: WholePass): IO[SpellCheckAnalysis] =
    givenWay >> beforeSlice >> IO {
      val until = System.nanoTime() + sliceBudget.toNanos
      pass.step(() => System.nanoTime() < until)
    }.flatMap {
      case Right(analysis) => passes.update(_ - uri).as(analysis)
      case Left(next)      => passes.update(_.updated(uri, next)) >> IO.cede >> readToEnd(uri, next)
    }

  /** Waits until [[DocumentAnalysisJob.GiveWayAfterKey]] has passed since the last typed key. */
  private def givenWay: IO[Unit] =
    (currentState, IO.monotonic).flatMapN { (state, now) =>
      state.runtime.typingActivity.quietUntilNanos
        .map(_ - TypingActivity.QuietWindow.toNanos + DocumentAnalysisJob.GiveWayAfterKey.toNanos - now.toNanos)
        .filter(_ > 0)
        .fold(IO.unit)(wait => IO.sleep(wait.nanos) >> givenWay)
    }

  /** Posts the previews of `snapshot` and waits for them to land. A preview a key beat to its commit is dropped, the
    * text it read gone, so it is made again on the text the key left, once the key has had its frame.
    */
  private def postPreviews(snapshot: AppState, dictionary: DictionarySnapshot): IO[Unit] =
    SpellPreview.of(snapshot, dictionary.context) match
      case Nil => IO.unit
      case previews =>
        posting.committed(EffectResult.SpellPreviewed(previews)).flatMap { landed =>
          IO.whenA(previews.exists(overtaken(landed, _)))(
            givenWay >> currentState.flatMap(postPreviews(_, dictionary))
          )
        }

  private def overtaken(state: AppState, preview: SpellPreview): Boolean =
    state.persisted.buffers.values.exists(buffer =>
      SpellChecker.diagnosticsUri(buffer) == preview.uri && !(buffer.document.content eq preview.content) &&
        SpellChecker.awaitsWholeCheck(state, buffer)
    )

  /** Work that cannot be interrupted runs on its own fiber, so only the wait for it is cancelled (see
    * [[HeldDictionary]]).
    */
  private def detachedBlocking[A](work: => A): IO[A] = IO.blocking(work).start.flatMap(_.joinWithNever)

  private def hasProseToCheck(state: AppState): Boolean =
    state.persisted.buffers.values.exists(buffer => buffer.usesTextFont && buffer.document.content.weight > 0)

private[manager] object DocumentAnalysisJob:

  /** How long after a typed key a whole check waits before reading on: time for the key and its frame. */
  val GiveWayAfterKey: FiniteDuration = 24.millis

  /** How long a slice of a whole check reads before giving the machine back. */
  val SliceBudget: FiniteDuration = 2500.micros
