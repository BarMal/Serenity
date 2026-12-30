package com.serenity.state.reducers

import java.nio.file.Paths

import com.serenity.config.AppMode
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.text.WordStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which buffers move by prose words (#3225), and that the editor's word keys use them there and code's stops
  * elsewhere.
  */
class ProseWordStyleReducerSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)
  private val paneId   = PaneId(0)

  private def buffer(text: String, file: Option[String] = Some("/w/chapter.txt"), language: Option[LanguageId] = None) =
    val plain = Buffer.fromString(bufferId, text)
    plain.copy(document = plain.document.copy(filePath = file.map(Paths.get(_)), language = language))

  private def stateWith(buffer: Buffer, mode: AppMode = AppMode.Code): AppState =
    val initial = AppState.initial
    val config  = initial.persisted.config
    initial.copy(persisted =
      initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        config = config.copy(appModeConfig = config.appModeConfig.copy(mode = mode))
      )
    )

  private def reduced(state: AppState, at: CursorPosition, event: TextEntryEvent): Buffer =
    val placed = state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updatedWith(bufferId)(_.map(_.copy(editing = EditingState(List(at)))))
      )
    )
    EditorEventReducer.reduce(event, paneId, placed).state.persisted.buffers(bufferId)

  private def caretAfter(state: AppState, at: CursorPosition, event: TextEntryEvent): CursorPosition =
    reduced(state, at, event).editing.cursorPositions.head

  private def textAfter(state: AppState, at: CursorPosition, event: TextEntryEvent): String =
    reduced(state, at, event).document.content.collect()

  behavior of "The word style of a buffer"

  it should "be prose for a saved plain-text file, Markdown or rich text, whatever the workspace" in {
    EditingContext.wordStyle(buffer("x"), AppMode.Code) shouldBe WordStyle.Prose
    EditingContext.wordStyle(buffer("x", language = Some(LanguageId.Markdown)), AppMode.Code) shouldBe WordStyle.Prose
  }

  it should "be code for a code file, whatever the workspace" in {
    EditingContext.wordStyle(buffer("x", Some("/w/A.scala"), Some(LanguageId.Scala)), AppMode.Prose) shouldBe
      WordStyle.Code
  }

  // Owner decision: an untitled plain-text buffer follows the workspace's mode.
  it should "follow the workspace's mode for an untitled plain-text buffer" in {
    EditingContext.wordStyle(buffer("x", file = None), AppMode.Prose) shouldBe WordStyle.Prose
    EditingContext.wordStyle(buffer("x", file = None), AppMode.Code) shouldBe WordStyle.Code
  }

  behavior of "Ctrl+Right and Ctrl+Left"

  it should "move by prose words in a prose buffer and by code's stops in a code buffer" in {
    val text  = "I don't know"
    val prose = stateWith(buffer(text))
    val code  = stateWith(buffer(text, Some("/w/A.scala"), Some(LanguageId.Scala)))

    caretAfter(prose, CursorPosition(0, 2), MoveWordRight) shouldBe CursorPosition(0, 8)
    caretAfter(code, CursorPosition(0, 2), MoveWordRight) shouldBe CursorPosition(0, 5)
    caretAfter(prose, CursorPosition(0, 8), MoveWordLeft) shouldBe CursorPosition(0, 2)
    caretAfter(code, CursorPosition(0, 8), MoveWordLeft) shouldBe CursorPosition(0, 6)
  }

  it should "pause at the end of a paragraph before going on to the next" in {
    val state = stateWith(buffer("first para.\n\nSecond para"))

    caretAfter(state, CursorPosition(0, 6), MoveWordRight) shouldBe CursorPosition(0, 11)
    caretAfter(state, CursorPosition(0, 11), MoveWordRight) shouldBe CursorPosition(2, 0)
    caretAfter(state, CursorPosition(2, 0), MoveWordLeft) shouldBe CursorPosition(0, 11)
  }

  it should "extend a selection by the same prose words" in {
    val extended = reduced(stateWith(buffer("He said, “Hello.” Then")), CursorPosition(0, 3), ExtendSelectionWordRight)

    extended.primarySelection shouldBe Some(Selection(CursorPosition(0, 3), CursorPosition(0, 9)))
  }

  /** The selection a word extension leaves, wherever the word move goes somewhere: anchored where it started, its focus
    * where the move would go.
    */
  private def extendsLikeMove(text: String, at: CursorPosition, extend: TextEntryEvent, move: TextEntryEvent) =
    val state  = stateWith(buffer(text))
    val target = caretAfter(state, at, move)
    if target != at then reduced(state, at, extend).primarySelection shouldBe Some(Selection(at, target))

  it should "extend a selection left by the same prose words as it moves" in {
    extendsLikeMove("He said, “Hello.” Then", CursorPosition(0, 22), ExtendSelectionWordLeft, MoveWordLeft)
    extendsLikeMove("He said, “Hello.” Then", CursorPosition(0, 17), ExtendSelectionWordLeft, MoveWordLeft)
  }

  it should "extend a selection across a paragraph's end in both directions, pausing there as the moves do" in {
    val text = "first para.\n\nSecond para"
    extendsLikeMove(text, CursorPosition(0, 6), ExtendSelectionWordRight, MoveWordRight)
    extendsLikeMove(text, CursorPosition(0, 11), ExtendSelectionWordRight, MoveWordRight)
    extendsLikeMove(text, CursorPosition(2, 0), ExtendSelectionWordLeft, MoveWordLeft)
  }

  it should "extend a selection through quotes and dashes in both directions" in
    List("wait—what now", "wait — what now", "She said “yes” twice").foreach { text =>
      (0 to text.length).foreach { column =>
        extendsLikeMove(text, CursorPosition(0, column), ExtendSelectionWordRight, MoveWordRight)
        extendsLikeMove(text, CursorPosition(0, column), ExtendSelectionWordLeft, MoveWordLeft)
      }
    }

  behavior of "Ctrl+Alt+Right in prose"

  it should "take code's smaller word steps, into the parts of a compound" in {
    caretAfter(stateWith(buffer("well-known fact")), CursorPosition(0, 0), MoveSubWordRight) shouldBe
      CursorPosition(0, 4)
  }

  behavior of "Ctrl+Backspace and Ctrl+Delete in prose"

  it should "delete the whole word, apostrophe and all" in {
    textAfter(stateWith(buffer("I don't")), CursorPosition(0, 7), DeleteWordBackward) shouldBe "I "
  }

  it should "join paragraphs without taking the full stop" in {
    textAfter(stateWith(buffer("first para.\n\nSecond")), CursorPosition(2, 0), DeleteWordBackward) shouldBe
      "first para.Second"
    textAfter(stateWith(buffer("first para.\n\nSecond")), CursorPosition(0, 11), DeleteWordForward) shouldBe
      "first para.Second"
  }

  it should "keep code's word delete in a code buffer" in {
    textAfter(
      stateWith(buffer("I don't", Some("/w/A.scala"), Some(LanguageId.Scala))),
      CursorPosition(0, 7),
      DeleteWordBackward
    ) shouldBe "I don'"
  }

  behavior of "Ctrl+D on a bare caret in prose"

  it should "select the bare word, apostrophe in, punctuation out" in {
    val selected = reduced(stateWith(buffer("He said, “don't.”")), CursorPosition(0, 12), SelectNextOccurrence)

    selected.primarySelection shouldBe Some(Selection(CursorPosition(0, 10), CursorPosition(0, 15)))
  }
