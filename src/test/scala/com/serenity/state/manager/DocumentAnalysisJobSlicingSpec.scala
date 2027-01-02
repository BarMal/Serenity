package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.testkit.TestControl
import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.config.AppConfig
import com.serenity.rope.Rope
import com.serenity.spellcheck.{IncrementalSpellFixture, SpellChecker}
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** The whole check of a document with nothing to continue from is read a slice at a time, giving way to the writer's
  * keys between slices, and a run cancelled partway leaves its progress for the next.
  */
class DocumentAnalysisJobSlicingSpec extends AnyFlatSpec with Matchers:

  import IncrementalSpellFixture.{given, *}

  private val text = Rope((0 until 200).map(line => if line % 30 == 0 then "teh cat" else "the cat").mkString("\n"))

  /** The document opened and never checked, with a key typed at `typedAt` on the monotonic clock. */
  private def opened(content: Rope, typedAt: Option[FiniteDuration] = None): AppState =
    val base = AppState.initial
    base.copy(
      persisted = base.persisted.copy(
        buffers = Map(bufferId -> Buffer(bufferId, Document(content))),
        bufferOrder = List(bufferId),
        config = AppConfig.default.withSpellCheck(config)
      ),
      runtime = base.runtime.copy(typingActivity =
        TypingActivity(typedAt.map(at => at.toNanos + TypingActivity.QuietWindow.toNanos))
      )
    )

  private val uri = SpellChecker.diagnosticsUri(opened(text).persisted.buffers(bufferId))

  final private case class Rig(
      job: DocumentAnalysisJob,
      source: Ref[IO, IO[AppState]],
      posted: Ref[IO, List[EffectResult]]
  )

  private def rig(sliceBudget: FiniteDuration, beforeSlice: IO[Unit] = IO.unit): IO[Rig] =
    for
      source <- Ref.of[IO, IO[AppState]](IO.pure(opened(text)))
      posted <- Ref.of[IO, List[EffectResult]](Nil)
      held   <- HeldDictionary.create(_ => snapshot)
    yield Rig(
      DocumentAnalysisJob(
        source.get.flatten,
        held,
        AnalysisPosting(
          result => posted.update(_ :+ result),
          result => posted.update(_ :+ result) >> source.get.flatten
        ),
        _ => IO.unit,
        IO.unit,
        IO.pure(false),
        NoOpLogger.impl[IO],
        sliceBudget,
        beforeSlice
      ),
      source,
      posted
    )

  private def isPreview(result: EffectResult): Boolean = result match
    case _: EffectResult.SpellPreviewed => true
    case _                              => false

  private def kinds(results: List[EffectResult]): List[String] = results.map(_.getClass.getSimpleName)

  private def completed(results: List[EffectResult]): Map[com.serenity.lsp.client.DocumentUri, List[String]] =
    results
      .collect { case done: EffectResult.DocumentAnalysisCompleted => done.analyzed }
      .lastOption
      .getOrElse(Map.empty)
      .view
      .mapValues(_.diagnostics.map(_.toString))
      .toMap

  "The whole check of a document" should "wait until 24 ms after the last typed key before reading it" in {
    val (early, late) = TestControl
      .executeEmbed(
        for
          rig   <- rig(DocumentAnalysisJob.SliceBudget)
          _     <- rig.source.set(IO.pure(opened(text, typedAt = Some(Duration.Zero))))
          run   <- rig.job.run.start
          _     <- IO.sleep(DocumentAnalysisJob.GiveWayAfterKey - 1.milli)
          early <- rig.posted.get
          _     <- IO.sleep(2.millis) >> run.joinWithNever
          late  <- rig.posted.get
        yield (early, late)
      )
      .unsafeRunSync()
    DocumentAnalysisJob.GiveWayAfterKey shouldBe 24.millis
    kinds(early) shouldBe List("SpellPreviewed")
    kinds(late) shouldBe List("SpellPreviewed", "DocumentAnalysisCompleted")
  }

  it should "post what a check in one go finds, read a line a slice" in {
    val posted = TestControl
      .executeEmbed(rig(Duration.Zero).flatMap(rig => rig.job.run >> rig.posted.get))
      .unsafeRunSync()
    completed(posted) shouldBe SpellChecker
      .analyzedEntries(opened(text), snapshot)
      .view
      .mapValues(_.diagnostics.map(_.toString))
      .toMap
  }

  "A whole check cancelled partway" should "leave its progress, and the next run carry on from it over a text edited past it" in {
    val later = text.insert(text.lineColumnToOffset(150, 0), "teh ").getOrElse(text)
    val (left, posted, after) = TestControl
      .executeEmbed(
        for
          rig   <- rig(Duration.Zero)
          reads <- Ref.of[IO, Int](0)
          // Five reads in, a key is typed: the run gives way partway, and is cancelled there.
          _ <- rig.source.set(
            reads
              .getAndUpdate(_ + 1)
              .flatMap(read => IO.monotonic.map(now => opened(text, Option.when(read >= 5)(now))))
          )
          run   <- rig.job.run.start
          _     <- IO.sleep(1.milli) >> run.cancel
          left  <- rig.job.passInProgress(uri)
          _     <- rig.source.set(IO.pure(opened(later)))
          _     <- rig.job.run
          after <- rig.job.passInProgress(uri)
          done  <- rig.posted.get
        yield (left, done, after)
      )
      .unsafeRunSync()
    left.exists(_ > 0) shouldBe true
    after shouldBe None
    completed(posted) shouldBe SpellChecker
      .analyzedEntries(opened(later), snapshot)
      .view
      .mapValues(_.diagnostics.map(_.toString))
      .toMap
  }

  "A whole check held before a slice" should "read no further until let go, then post what a check in one go finds" in {
    val (held, slices, posted) = TestControl
      .executeEmbed(
        for
          slices <- Ref.of[IO, Int](0)
          gate   <- Deferred[IO, Unit]
          hook = slices.updateAndGet(_ + 1).flatMap(slice => IO.whenA(slice == 3)(gate.get))
          rig    <- rig(Duration.Zero, hook)
          run    <- rig.job.run.start
          _      <- IO.sleep(1.milli)
          held   <- rig.job.passInProgress(uri)
          _      <- gate.complete(()) >> run.joinWithNever
          count  <- slices.get
          posted <- rig.posted.get
        yield (held, count, posted)
      )
      .unsafeRunSync()
    held shouldBe Some(2)
    slices shouldBe text.lineCount
    completed(posted) shouldBe SpellChecker
      .analyzedEntries(opened(text), snapshot)
      .view
      .mapValues(_.diagnostics.map(_.toString))
      .toMap
  }

  "A preview beaten to its commit by a key" should "be made again on the text the key left, before the whole check" in {
    val typed = text.insert(text.lineColumnToOffset(1, 0), "teh ").getOrElse(text)
    def keyed(state: AppState, at: FiniteDuration): AppState =
      val key = opened(typed, typedAt = Some(at))
      state.copy(
        persisted = state.persisted.copy(buffers =
          state.persisted.buffers.updatedWith(bufferId)(
            _.map(buffer => buffer.copy(document = buffer.document.copy(content = typed, isDirty = true)))
          )
        ),
        runtime = state.runtime.copy(typingActivity = key.runtime.typingActivity)
      )
    val (marked, previews, whole) = TestControl
      .executeEmbed(
        for
          state  <- Ref.of[IO, AppState](opened(text))
          posted <- Ref.of[IO, List[EffectResult]](Nil)
          raced  <- Ref.of[IO, Boolean](false)
          gate   <- Deferred[IO, Unit]
          held   <- HeldDictionary.create(_ => snapshot)
          // The first preview's commit finds a key committed just ahead of it.
          commit = (result: EffectResult) =>
            (raced.getAndSet(true), IO.monotonic).flatMapN { (already, now) =>
              val first = !already && isPreview(result)
              posted.update(_ :+ result) >>
                state.updateAndGet(current =>
                  EffectResult.applyIfCurrent(if first then keyed(current, now) else current, result)
                )
            }
          job = DocumentAnalysisJob(
            state.get,
            held,
            AnalysisPosting(result => commit(result).void, commit),
            _ => IO.unit,
            IO.unit,
            IO.pure(false),
            NoOpLogger.impl[IO],
            DocumentAnalysisJob.SliceBudget,
            gate.get
          )
          run     <- job.run.start
          _       <- IO.sleep(DocumentAnalysisJob.GiveWayAfterKey * 4)
          now     <- state.get
          results <- posted.get
          _       <- gate.complete(()) >> run.joinWithNever
        yield (
          now.runtime.languageService.diagnosticsState.diagnostics
            .get(uri)
            .fold(List.empty[Int])(_.all.map(_.range.start.line)),
          results.count(isPreview),
          kinds(results).contains("DocumentAnalysisCompleted")
        )
      )
      .unsafeRunSync()
    previews shouldBe 2
    whole shouldBe false
    marked should contain allOf (0, 1, 30)
  }
