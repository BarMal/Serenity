package com.serenity.state.manager

import java.lang.management.ManagementFactory

import com.serenity.config.AppConfig
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, Rope}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A publish that is not an edit's carry has its damage built from every mark that came or went. Its cost must grow
  * with the number of marks, not their square: measured by the bytes the measuring thread allocates per mark, with 10
  * and with 2,000 marks published, a fold that renormalizes everything gathered so far at every mark shows up as a
  * ratio in the hundreds, where one normalization over them all allocates about the same per mark either way.
  */
class DiagnosticDamageScalingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val threadMemory = ManagementFactory.getThreadMXBean match
    case sun: com.sun.management.ThreadMXBean => Some(sun)
    case _                                    => None

  private def allocated(): Long =
    threadMemory.fold(0L)(_.getThreadAllocatedBytes(Thread.currentThread.threadId))

  private val bufferId = BufferId(0)

  private def mark(line: Int): Diagnostic =
    Diagnostic(
      LspRange(LspPosition(line, 0), LspPosition(line, 3)),
      Some(DiagnosticSeverity.Information),
      "Possible spelling issue",
      source = Some(SpellChecker.Source),
      code = Some(SpellChecker.UnknownWordCode)
    )

  /** A document of `marks` lines, before and after a publish that marks the first word of each. */
  private def publishing(marks: Int): (AppState, AppState) =
    val initial = AppState.initial(AppConfig.conventional)
    val buffer  = initial.persisted.buffers(bufferId)
    val written =
      buffer.copy(document = buffer.document.copy(content = Rope(Vector.fill(marks)("teh cat").mkString("\n"))))
    val before =
      initial.copy(persisted = initial.persisted.copy(buffers = initial.persisted.buffers.updated(bufferId, written)))
    val held = before.runtime.languageService.diagnosticsState
    val after = before.copy(runtime =
      before.runtime.copy(languageService =
        before.runtime.languageService.copy(diagnosticsState =
          held.published(SpellChecker.diagnosticsUri(written), (0 until marks).toList.map(mark))
        )
      )
    )
    before -> after

  private def bytesPerMark(marks: Int, warmups: Int, runs: Int): Long =
    val (before, after) = publishing(marks)
    (0 until warmups).foreach(_ => DamageProducer.forTransition(before, after))
    val start = allocated()
    (0 until runs).foreach(_ => DamageProducer.forTransition(before, after))
    (allocated() - start) / runs / marks

  "A publish of many marks" should "damage every marked line" in {
    val (before, after) = publishing(2_000)
    val damage          = DamageProducer.forTransition(before, after)
    List(0, 1, 1_000, 1_999).filterNot(Damage.damagesLine(bufferId, damage, _)) shouldBe empty
  }

  it should "allocate about as much per mark with 2,000 marks as with 10" in {
    assume(threadMemory.isDefined, "thread allocation counters unavailable")
    val few  = bytesPerMark(10, warmups = 3_000, runs = 2_000)
    val many = bytesPerMark(2_000, warmups = 20, runs = 20)
    info(f"[SCALING] diagnostic damage: 10 marks=$few%,d B/mark  2,000 marks=$many%,d B/mark")
    many.toDouble should be < (few.toDouble * 4.0 + 256.0)
  }
