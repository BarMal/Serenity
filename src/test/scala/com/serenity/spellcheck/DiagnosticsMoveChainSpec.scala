package com.serenity.spellcheck

import java.lang.management.ManagementFactory

import com.serenity.lsp.client.DocumentUri
import com.serenity.rope.{ChangeSet, Rope}
import com.serenity.spellcheck.IncrementalSpellFixture.{*, given}
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame can span several transitions -- a key's edit, then the publish of the check it started -- and each records
  * the move it made of the document's diagnostics. The frame takes the moves that lead from what it drew last to what
  * it draws now as one, rather than comparing the two lists whole, and still repaints every line the comparison would.
  */
class DiagnosticsMoveChainSpec extends AnyFlatSpec with Matchers:

  private def uriOf(state: AppState): DocumentUri = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))

  private def shown(state: AppState): LineDiagnostics =
    state.runtime.languageService.diagnosticsState.diagnostics.getOrElse(uriOf(state), LineDiagnostics.empty)

  /** `state` with `inserted` typed over `removed` characters at `at`, carried through its commit as an edit is. */
  private def typed(state: AppState, at: Int, removed: Int, inserted: String): AppState =
    val buffer  = state.persisted.buffers(bufferId)
    val content = buffer.document.content
    val start   = at.min(content.weight)
    val end     = (start + removed).min(content.weight)
    val next    = Rope(content.sliceString(0, start) + inserted + content.sliceString(end, content.weight))
    val change  = ChangeSet.single(content.weight, start, end, inserted)
    val edited = state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updated(bufferId, buffer.copy(document = buffer.document.edited(next, change)))
      )
    )
    DiagnosticsEditRemap.carried(state, edited)

  /** `state` with a check of it published, windowed where it can be. */
  private def published(state: AppState): AppState =
    SpellChecker.applyIfCurrent(
      state,
      SpellChecker.analyzedEntries(state, snapshot),
      SpellChecker.analysisFingerprints(state, Nil),
      Nil
    )

  private def checked(text: String): AppState = published(stateWith(Rope(text)))

  private def offsetOf(state: AppState, line: Int, column: Int): Int =
    state.persisted.buffers(bufferId).document.content.lineColumnToOffset(line, column)

  private def prose(paragraphs: Int): String = Vector.fill(paragraphs)("the cat sat on teh mat").mkString("\n\n")

  "A windowed publish" should "name the marks that came or went, as an edit names the ones it reshaped" in {
    val first  = checked(prose(40))
    val edited = typed(first, offsetOf(first, 40, 4), 0, "dgo ")
    val after  = published(edited)
    val move   = after.runtime.languageService.diagnosticsState.lastMoves(uriOf(after))
    move.before should be theSameInstanceAs shown(edited)
    def counts(state: AppState) = shown(state).all.groupMapReduce(identity)(_ => 1)(_ + _)
    val (was, now)              = (counts(edited), counts(after))
    val cameOrWent = (was.keySet ++ now.keySet).toList.flatMap { mark =>
      List.fill((was.getOrElse(mark, 0) - now.getOrElse(mark, 0)).abs)(mark.range)
    }
    cameOrWent should not be empty
    move.retouched.map(_.sortBy(range => (range.start.line, range.start.character))) shouldBe
      Some(cameOrWent.sortBy(range => (range.start.line, range.start.character)).toVector)
  }

  "A key's edit and then its check's publish, in one frame" should "be taken as one move from the frame's before" in {
    val first = checked(prose(40))
    val after = published(typed(first, offsetOf(first, 40, 4), 0, "dgo "))
    val move  = after.runtime.languageService.diagnosticsState.moveBetween(uriOf(after), shown(first), shown(after))
    move.map(known => (known.before eq shown(first), known.after eq shown(after))) shouldBe Some((true, true))
  }

  it should "leave a frame drawn between the two with the publish's move alone" in {
    val first  = checked(prose(40))
    val edited = typed(first, offsetOf(first, 40, 4), 0, "dgo ")
    val after  = published(edited)
    val chain  = after.runtime.languageService.diagnosticsState
    chain.moveBetween(uriOf(after), shown(edited), shown(after)) shouldBe chain.lastMoves.get(uriOf(after))
  }

  private val threadMemory = ManagementFactory.getThreadMXBean match
    case sun: com.sun.management.ThreadMXBean => Some(sun)
    case _                                    => None

  private def allocated(): Long =
    threadMemory.fold(0L)(_.getThreadAllocatedBytes(Thread.currentThread.threadId))

  /** The bytes a frame over a key typed near the top and its check's publish allocates, with `below` paragraphs after.
    */
  private def frameBytes(below: Int, warmups: Int, runs: Int): Long =
    val first = checked(prose(below + 2))
    val after = published(typed(first, offsetOf(first, 0, 4), 0, "dgo "))
    (0 until warmups).foreach(_ => DamageProducer.forTransition(first, after))
    val start = allocated()
    (0 until runs).foreach(_ => DamageProducer.forTransition(first, after))
    (allocated() - start) / runs

  it should "cost about as much with 2,000 marks below the caret as with 10" in {
    assume(threadMemory.isDefined, "thread allocation counters unavailable")
    val few  = frameBytes(10, warmups = 2_000, runs = 1_000)
    val many = frameBytes(2_000, warmups = 50, runs = 50)
    info(f"[SCALING] edit and publish in one frame: 10 marks below=$few%,d B  2,000 below=$many%,d B")
    many.toDouble should be < (few.toDouble * 4.0 + 16_384.0)
  }

  "A fix that clears the last mark below, its publish, and an Enter above, in one frame" should
    "repaint the line the mark was drawn on" in {
      val first = checked("the cat\n\nthe mat\n\nhello\n\nteh dog")
      shown(first).all.map(_.range.start.line) shouldBe List(6)
      val fixed = published(typed(first, offsetOf(first, 6, 0), 3, "the"))
      shown(fixed).all shouldBe empty
      val end = typed(fixed, 0, 0, "\n")
      Damage.damagesLine(bufferId, DamageProducer.forTransition(first, end), 6) shouldBe true
    }
