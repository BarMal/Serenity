package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.{IO, Ref}
import com.serenity.config.AppConfig
import com.serenity.rope.{Balance, ChangeSet}
import com.serenity.spellcheck.{DictionarySnapshot, SpellChecker}
import com.serenity.state.effects.EffectLanes
import com.serenity.state.models.{AppState, Buffer, BufferId}
import com.serenity.testkit.VirtualTime.runVirtual
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A document just opened is checked at once: the analysis debounce is there to let a burst of typing settle, and an
  * opened document has no typing to wait for, so its squiggles would arrive a debounce late for nothing (#3225). Once
  * it is checked, or as soon as it is typed into, the debounce applies as before.
  */
class FirstDocumentAnalysisSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(1)

  private def startOffset(effect: DebouncedEffect): FiniteDuration =
    runVirtual(
      Ref.of[IO, Vector[FiniteDuration]](Vector.empty).flatMap { ran =>
        EffectLanes.resource((_, _) => IO.unit).use { lanes =>
          val job = IO.monotonic.flatMap(at => ran.update(_ :+ at))
          lanes.submitAfter(effect.lane, effect.delay, job, effect.maxWait) >> lanes.drain >> ran.get
        }
      }
    ).headOption.getOrElse(Duration.Zero)

  private def holding(buffer: Buffer, config: AppConfig = AppConfig.default): AppState =
    val base = AppState.initial
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        config = config
      )
    )

  private val opened: AppState = holding(Buffer.fromString(bufferId, "The morning light came slowly.\n"))

  private def checked(state: AppState): AppState =
    val entries = SpellChecker.analyzedEntries(state, DictionarySnapshot.unloaded)
    state.copy(runtime =
      state.runtime.copy(languageService =
        state.runtime.languageService
          .copy(diagnosticsState = state.runtime.languageService.diagnosticsState.copy(spellCheckCache = entries))
      )
    )

  private def typedInto(state: AppState): AppState =
    val buffer  = state.persisted.buffers(bufferId)
    val content = buffer.document.content
    val typed = buffer.document
      .applied(ChangeSet.single(content.weight, 0, 0, "x"))
      .getOrElse(fail("the edit did not apply"))
    state.copy(persisted =
      state.persisted.copy(buffers = state.persisted.buffers.updated(bufferId, buffer.copy(document = typed)))
    )

  private val debounce = AppConfig.default.analysisDebounce

  "A document just opened" should "be checked without waiting out the analysis debounce" in {
    SpellChecker.analyzedEntries(opened, DictionarySnapshot.unloaded) should not be empty
    startOffset(DebouncedEffects.documentAnalysisFor(opened)) shouldBe Duration.Zero
  }

  "An empty document just created" should "wait out the debounce, as it has nothing to mark" in {
    startOffset(DebouncedEffects.documentAnalysisFor(holding(Buffer.fromString(bufferId, "")))) shouldBe debounce
  }

  "Typing after the first check" should "wait out the debounce, never schedule a check at once" in {
    startOffset(DebouncedEffects.documentAnalysisFor(typedInto(checked(opened)))) shouldBe debounce
  }

  "Typing before the first check lands" should "wait out the debounce too" in {
    startOffset(DebouncedEffects.documentAnalysisFor(typedInto(opened))) shouldBe debounce
  }

  "A document checked once and not typed into since" should "wait out the debounce" in {
    startOffset(DebouncedEffects.documentAnalysisFor(checked(opened))) shouldBe debounce
  }

  "A document spell check does not read" should "wait out the debounce" in {
    val off = AppConfig.default.withSpellCheck(AppConfig.default.languageToolsConfig.spellCheck.copy(enabled = false))
    startOffset(DebouncedEffects.documentAnalysisFor(holding(opened.persisted.buffers(bufferId), off))) shouldBe
      debounce
  }

  "The bound on waiting" should "stay what the configured debounce gives" in {
    DebouncedEffects.documentAnalysisFor(opened).maxWait shouldBe
      DebouncedEffects.documentAnalysis(debounce).maxWait
  }
