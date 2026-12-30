package com.serenity.spellcheck

import com.serenity.lsp.model.Diagnostic
import com.serenity.rope.{ChangeSet, Rope}
import com.serenity.spellcheck.IncrementalSpellFixture.{*, given}
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** No state the writer can see marks a correctly spelled word (the owner's report: correct words were squiggled for a
  * moment, then cleared). A check runs on the text as it was when it started; by the time it is published the writer
  * may have typed on, and what it found must not land on words that are correct now.
  */
class StaleSpellMarkSpec extends AnyFlatSpec with Matchers:

  /** `state` with `change` applied to its text as a recorded edit, and the caret at `caret` on line 0. */
  private def typed(state: AppState, change: ChangeSet, caret: Int): AppState =
    val buffer  = state.persisted.buffers(bufferId)
    val content = change.applyTo(buffer.document.content).getOrElse(fail(s"$change does not apply"))
    val next = state.copy(persisted =
      state.persisted.copy(buffers =
        Map(
          bufferId -> buffer.copy(
            document = buffer.document.edited(content, change),
            editing = EditingState(List(CursorPosition(0, caret)))
          )
        )
      )
    )
    DiagnosticsEditRemap.carried(state, next)

  /** The spell marks the writer sees in `state`: those published, less any on the word being typed. */
  private def seen(state: AppState): List[Diagnostic] =
    val byLine = published(state).groupBy(_.range.start.line)
    SpellChecker.withoutWordInProgress(state, bufferId, byLine).values.flatten.toList

  /** The whole words of line 0 that `marks` fall on, read from `state`'s text: a mark on part of a word is a mark on
    * that word as the writer sees it.
    */
  private def marked(state: AppState, marks: List[Diagnostic]): List[String] =
    val line = state.persisted.buffers(bufferId).document.content.getLine(0).getOrElse("")
    marks.map { mark =>
      val (start, end) =
        WordInProgress
          .wordAround(line, mark.range.start.character)
          .getOrElse((mark.range.start.character, mark.range.end.character))
      line.substring(start, end.min(line.length))
    }

  private def correct(word: String): Boolean = dictionary.knows(DictionaryWord.normalize(word))

  "A check of a word still being typed, published once the word is finished" should "not mark the finished word" in {
    val checked = stateWith(Rope("the cat "))
    val partway = typed(checked, ChangeSet.single(8, 8, 8, "wor"), caret = 11)
    val running = SpellChecker.analyzedEntries(partway, snapshot)
    val started = SpellChecker.analysisFingerprints(partway, snapshot.fingerprints)
    SpellChecker.analyzedEntries(partway, snapshot).values.flatMap(_.diagnostics).map(_.range.start.character) should
      contain(8)
    val finished = typed(partway, ChangeSet.single(11, 11, 11, "ld "), caret = 14)
    val shown    = SpellChecker.applyIfCurrent(finished, running, started, snapshot.fingerprints)
    marked(shown, seen(shown)).filter(correct) shouldBe empty
  }

  "A misspelling corrected in place" should "not stay marked once the caret leaves it, before the next check" in {
    val checked = stateWith(Rope("teh cat sat"))
    marked(checked, seen(checked)) shouldBe List("teh")
    val corrected = typed(checked, ChangeSet.single(11, 1, 3, "he"), caret = 3)
    val leftIt    = typed(corrected, ChangeSet.single(11, 11, 11, " on"), caret = 14)
    marked(leftIt, seen(leftIt)).filter(correct) shouldBe empty
  }

  "A check published after the misspelling it found was corrected" should "not mark the corrected word" in {
    val checked = stateWith(Rope("teh cat sat"))
    val running = SpellChecker.analyzedEntries(checked, snapshot)
    val started = SpellChecker.analysisFingerprints(checked, snapshot.fingerprints)
    val fixed   = typed(checked, ChangeSet.single(11, 1, 3, "he"), caret = 11)
    val shown   = SpellChecker.applyIfCurrent(fixed, running, started, snapshot.fingerprints)
    marked(shown, seen(shown)).filter(correct) shouldBe empty
  }

  // A rebuilt document leaves a frame no carried move to follow, so it looks every mark up again (the
  // edit-and-publish render benchmark's precondition).
  "A key typed inside a marked word, then its check" should "carry the document's marks as one move" in {
    def publishedCheck(state: AppState): AppState =
      SpellChecker.applyIfCurrent(
        state,
        SpellChecker.analyzedEntries(state, snapshot),
        SpellChecker.analysisFingerprints(state, snapshot.fingerprints),
        snapshot.fingerprints
      )
    // A second misspelling keeps the document's marks from emptying when the first one's verdict is dropped.
    val checked = publishedCheck(stateWith(Rope("teh cat sta")))
    val uri     = SpellChecker.diagnosticsUri(checked.persisted.buffers(bufferId))
    val shown   = publishedCheck(typed(checked, ChangeSet.single(11, 1, 1, "x"), caret = 2))
    val state   = shown.runtime.languageService.diagnosticsState
    val move = for
      was  <- checked.runtime.languageService.diagnosticsState.diagnostics.get(uri)
      now  <- state.diagnostics.get(uri)
      move <- state.moveBetween(uri, was, now)
    yield move
    move.map(_.shiftedFrom) shouldBe Some(None)
  }
