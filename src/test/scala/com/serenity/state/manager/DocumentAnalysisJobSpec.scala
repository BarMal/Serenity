package com.serenity.state.manager

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.config.AppConfig
import com.serenity.rope.Rope
import com.serenity.spellcheck.IncrementalSpellFixture
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** The document analysis job posts the lines on screen of a document just opened before the whole check of it (#3225).
  */
class DocumentAnalysisJobSpec extends AnyFlatSpec with Matchers:

  import IncrementalSpellFixture.{given, *}

  private val opened: AppState =
    val base = AppState.initial
    val text = Rope((0 until 100).map(line => if line % 30 == 0 then "teh cat" else "the cat").mkString("\n"))
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> Buffer(bufferId, Document(text))),
        bufferOrder = List(bufferId),
        config = AppConfig.default.withSpellCheck(config)
      )
    )

  /** What a run of the job over `state` posts, in order. */
  private def posted(state: AppState, shuttingDown: Boolean = false): List[EffectResult] =
    (for
      results <- Ref.of[IO, List[EffectResult]](Nil)
      held    <- HeldDictionary.create(_ => snapshot)
      _ <- DocumentAnalysisJob(
        IO.pure(state),
        held,
        AnalysisPosting(result => results.update(result :: _), result => results.update(result :: _).as(state)),
        _ => IO.unit,
        IO.unit,
        IO.pure(shuttingDown),
        NoOpLogger.impl[IO]
      ).run
      found <- results.get
    yield found.reverse).unsafeRunSync()

  "The analysis of a document just opened" should "post the lines on screen, then the whole document" in {
    val results = posted(opened)
    results.map(_.getClass.getSimpleName) shouldBe List("SpellPreviewed", "DocumentAnalysisCompleted")
    val previewed = results.take(1).foldLeft(opened)(EffectResult.applyIfCurrent(_, _))
    published(previewed).map(_.range.start.line) shouldBe List(0, 30)
    val whole = results.foldLeft(opened)(EffectResult.applyIfCurrent(_, _))
    published(whole) shouldBe published(results.drop(1).foldLeft(opened)(EffectResult.applyIfCurrent(_, _)))
    published(whole).map(_.range.start.line) shouldBe List(0, 30, 60, 90)
  }

  "The analysis of a document already checked" should "post only the whole document" in {
    val checked = refreshed(opened)
    posted(checked).map(_.getClass.getSimpleName) shouldBe List("DocumentAnalysisCompleted")
  }

  "An analysis once shutdown is asked for" should "post nothing" in {
    posted(opened, shuttingDown = true) shouldBe empty
  }
