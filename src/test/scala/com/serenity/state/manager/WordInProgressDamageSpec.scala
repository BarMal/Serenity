package com.serenity.state.manager

import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Holding a word back from its spell-check mark, or letting it go, changes how its line is drawn without changing the
  * text or the marks, so the line is repainted whichever row of a wrapped paragraph the word sits on.
  */
class WordInProgressDamageSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)

  private val base: AppState =
    val initial = AppState.initial(com.serenity.config.AppConfig.conventional)
    val buffer  = initial.persisted.buffers(bufferId)
    initial.copy(persisted =
      initial.persisted.copy(buffers =
        initial.persisted.buffers.updated(
          bufferId,
          buffer.copy(document = buffer.document.copy(content = Rope(List.fill(10)("teh cat sat").mkString("\n"))))
        )
      )
    )

  private def holding(word: WordInProgress): AppState = base.copy(runtime = base.runtime.copy(wordInProgress = word))

  "Letting go of a held word" should "repaint its line" in {
    val held = WordInProgress.Held(HeldWord(bufferId, 4, 0, 3))
    Damage.coarsenToRows(bufferId, DamageProducer.forTransition(holding(held), holding(WordInProgress.Idle))) should
      contain(4)
  }

  "Holding a word" should "repaint its line" in {
    val held = WordInProgress.Held(HeldWord(bufferId, 7, 4, 7))
    Damage.coarsenToRows(bufferId, DamageProducer.forTransition(holding(WordInProgress.Idle), holding(held))) should
      contain(7)
  }

  "Moving the hold to another line" should "repaint both lines" in {
    val from = WordInProgress.Held(HeldWord(bufferId, 2, 0, 3))
    val to   = WordInProgress.Held(HeldWord(bufferId, 6, 0, 3))
    Damage.coarsenToRows(bufferId, DamageProducer.forTransition(holding(from), holding(to))) should
      contain allOf (2, 6)
  }

  "An unchanged hold" should "repaint nothing" in {
    val held = WordInProgress.Held(HeldWord(bufferId, 4, 0, 3))
    DamageProducer.forTransition(holding(held), holding(held)) shouldBe Damage.Nothing
  }
