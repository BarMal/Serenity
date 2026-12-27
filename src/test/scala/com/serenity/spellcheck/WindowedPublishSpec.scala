package com.serenity.spellcheck

import scala.util.Random

import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{ChangeSet, Rope}
import com.serenity.spellcheck.IncrementalSpellFixture.{*, given}
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import com.serenity.state.reducers.SpellingIgnoreReducer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A spell check's result is published by replacing only the lines its analysis read again, when what is shown is still
  * the last publish carried through the edits since. Whatever the edits, the snapshots, the ignores and the other
  * servers' diagnostics in between, it shows exactly what publishing the whole result shows, and says which lines that
  * changed.
  */
class WindowedPublishSpec extends AnyFlatSpec with Matchers:

  private val words = Vector("the", "cat", "teh", "dgo", "sat", "on", "wrld", "mat", "\n", "\n\n", "hello", "xq", "zzv")

  private def textOf(rnd: Random, count: Int): String =
    Vector.fill(count)(words(rnd.nextInt(words.length))).mkString(" ")

  private def uriOf(state: AppState): DocumentUri = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))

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

  private def withOtherServer(state: AppState): AppState =
    val other = Diagnostic(
      LspRange(LspPosition(0, 0), LspPosition(0, 1)),
      Some(DiagnosticSeverity.Warning),
      "from another server",
      source = Some("other")
    )
    val held = state.runtime.languageService.diagnosticsState
    val now  = held.diagnostics.get(uriOf(state)).fold(List(other))(other :: _.all)
    state.copy(runtime =
      state.runtime.copy(languageService =
        state.runtime.languageService.copy(diagnosticsState = held.published(uriOf(state), now))
      )
    )

  private def shown(state: AppState): List[Diagnostic] =
    state.runtime.languageService.diagnosticsState.diagnostics.get(uriOf(state)).fold(Nil)(_.all)

  "A windowed publish" should "show what publishing the whole result shows, and name every line it changed" in {
    val rnd = Random(20261226L)
    val windowedPublishes = (0 until 300).map { round =>
      val start = stateWith(Rope(textOf(rnd, 2 + rnd.nextInt(60))))
      val (_, _, checks) = (0 until 12).foldLeft(
        (start, Option.empty[(Map[DocumentUri, SpellCheckCacheEntry], Map[DocumentUri, SpellCheckFingerprint])], 0)
      ) {
        case ((state, lane, checks), _) =>
          rnd.nextInt(10) match
            case 0 | 1 | 2 | 3 =>
              val length = state.persisted.buffers(bufferId).document.content.weight
              (typed(state, rnd.nextInt(length + 1), rnd.nextInt(4), textOf(rnd, rnd.nextInt(3))), lane, checks)
            case 4 | 5 =>
              (
                state,
                Some(SpellChecker.analyzedEntries(state, snapshot) -> SpellChecker.analysisFingerprints(state, Nil)),
                checks
              )
            case 6 =>
              (SpellingIgnoreReducer.ignoreEverywhere(state, words(rnd.nextInt(words.length))), lane, checks)
            case 7 => (withOtherServer(state), lane, checks)
            case _ =>
              lane.fold((state, lane, checks)) { (entries, expected) =>
                val windowed = SpellChecker.applyIfCurrent(state, entries, expected, Nil)
                val whole    = SpellChecker.fullyPublished(state, entries, expected, Nil)
                val before   = state.runtime.languageService.diagnosticsState.diagnostics.get(uriOf(state))
                val after    = windowed.runtime.languageService.diagnosticsState.diagnostics.get(uriOf(state))
                val named = windowed.runtime.languageService.diagnosticsState.lastMoves
                  .get(uriOf(state))
                  .filter(move => before.exists(_ eq move.before) && after.exists(_ eq move.after))
                  .map(_.lines)
                withClue(s"round $round: ${state.persisted.buffers(bufferId).document.content.collect()}: ") {
                  shown(windowed) shouldBe shown(whole)
                  named.foreach(lines =>
                    AnnotationLineIndex
                      .changedLines(
                        before.getOrElse(LineDiagnostics.empty),
                        after.getOrElse(LineDiagnostics.empty)
                      )
                      .diff(lines) shouldBe empty
                  )
                }
                (windowed, None, checks + named.size)
              }
          end match
      }
      checks
    }.sum
    windowedPublishes should be > 0
  }

  it should "leave a frame that also typed an Enter above marks damaging every line they left or moved to" in {
    val published = stateWith(Rope("the cat\n\nteh mat\n\nhello\n\nteh mat"))
    val first = SpellChecker.applyIfCurrent(
      published,
      SpellChecker.analyzedEntries(published, snapshot),
      SpellChecker.analysisFingerprints(published, Nil),
      Nil
    )
    val shownFirst = shown(first).map(_.range.start.line)
    val edited     = typed(first, 0, 0, "\n")
    val checked    = SpellChecker.analyzedEntries(edited, snapshot)
    val after      = SpellChecker.applyIfCurrent(edited, checked, SpellChecker.analysisFingerprints(edited, Nil), Nil)
    val carried    = edited.runtime.languageService.diagnosticsState.diagnostics(uriOf(edited))
    // The publish's move, over what the Enter left, replaces the Enter's own: the frame must not trust it.
    after.runtime.languageService.diagnosticsState.lastMoves(uriOf(after)).before should be theSameInstanceAs carried
    shownFirst shouldBe List(2, 6)
    shown(after).map(_.range.start.line) shouldBe List(3, 7)
    val damage = DamageProducer.forTransition(first, after)
    List(2, 3, 6, 7).filterNot(Damage.damagesLine(bufferId, damage, _)) shouldBe empty
  }

  it should "replace only the lines the check read again in a long document" in {
    val paragraphs = Vector.fill(200)("the cat sat on teh mat").mkString("\n\n")
    val published  = stateWith(Rope(paragraphs))
    val lane       = SpellChecker.analyzedEntries(published, snapshot)
    val first   = SpellChecker.applyIfCurrent(published, lane, SpellChecker.analysisFingerprints(published, Nil), Nil)
    val caret   = first.persisted.buffers(bufferId).document.content.lineColumnToOffset(200, 4)
    val edited  = typed(first, caret, 0, "dgo ")
    val checked = SpellChecker.analyzedEntries(edited, snapshot)
    val after   = SpellChecker.applyIfCurrent(edited, checked, SpellChecker.analysisFingerprints(edited, Nil), Nil)
    val before  = edited.runtime.languageService.diagnosticsState.diagnostics(uriOf(edited))
    val move    = after.runtime.languageService.diagnosticsState.lastMoves(uriOf(after))
    move.before should be theSameInstanceAs before
    move.after should be theSameInstanceAs after.runtime.languageService.diagnosticsState.diagnostics(uriOf(after))
    move.lines should contain(200)
    move.lines.size should be <= 3
    shown(after) shouldBe shown(
      SpellChecker.fullyPublished(edited, checked, SpellChecker.analysisFingerprints(edited, Nil), Nil)
    )
  }
