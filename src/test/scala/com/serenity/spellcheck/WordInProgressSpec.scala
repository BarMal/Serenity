package com.serenity.spellcheck

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.traverse.*
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.{setBufferForPane, setCursorPosition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** The word being typed is held back from its spell-check mark until the caret leaves it. Only typing holds a word: a
  * caret that lands in a word any other way -- a click, an arrow, an undo -- leaves its mark showing.
  */
class WordInProgressSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance(weightBalance = 3, heightBalance = 1, leafChunkSize = 30)

  /** The held word after `events`, starting from `text` with the caret at `line`:`column`. */
  private def heldAfter(text: String, line: Int, column: Int)(events: (StateManager, PaneId) => IO[Unit]) =
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    (for
      logger <- IO.pure(LoggerFactory[IO].getLogger(using LoggerName("WordInProgressSpec")))
      manager <- acquire(
        StateManager(
          logger,
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      bufferId <- manager.createBuffer(text, None)
      initial  <- manager.getCurrentState
      paneId = initial.persisted.layout.editorPanes.keys.head
      _     <- manager.setBufferForPane(paneId, bufferId)
      _     <- manager.setCursorPosition(paneId, line, column)
      _     <- events(manager, paneId)
      state <- manager.getCurrentState
    yield (bufferId, state.runtime.wordInProgress)).unsafeRunSync()

  private def typed(text: String): List[Event] = text.toList.map(InsertChar(_))

  "Typing a word" should "hold it while the caret stays on it" in {
    val (bufferId, held) = heldAfter("the cat ", 0, 8)((manager, _) => typed("teh").traverse(manager.applyEvent).void)
    held shouldBe WordInProgress.Held(HeldWord(bufferId, 0, 8, 11))
  }

  it should "let it go once a space ends the word" in {
    val (_, held) = heldAfter("the cat ", 0, 8)((manager, _) => typed("teh ").traverse(manager.applyEvent).void)
    held shouldBe WordInProgress.Idle
  }

  it should "let it go once the caret is moved off the word" in {
    val (_, held) = heldAfter("the cat ", 0, 8)((manager, _) =>
      (typed("teh") ++ List(MoveWordLeft, MoveWordLeft)).traverse(manager.applyEvent).void
    )
    held shouldBe WordInProgress.Idle
  }

  it should "keep it held through a correction made with backspace" in {
    val (bufferId, held) =
      heldAfter("the cat ", 0, 8)((manager, _) => (typed("tehh") :+ DeleteBackward).traverse(manager.applyEvent).void)
    held shouldBe WordInProgress.Held(HeldWord(bufferId, 0, 8, 11))
  }

  it should "keep it held while the caret moves within it" in {
    val (bufferId, held) =
      heldAfter("the cat ", 0, 8)((manager, _) => (typed("teh") :+ MoveLeft).traverse(manager.applyEvent).void)
    held shouldBe WordInProgress.Held(HeldWord(bufferId, 0, 8, 11))
  }

  "A caret placed in a word without typing" should "hold nothing" in {
    val (_, held) = heldAfter("the cta sat", 0, 6)((_, _) => IO.unit)
    held shouldBe WordInProgress.Idle
  }

  it should "let go of a held word when placed elsewhere, as a click does" in {
    val (_, held) = heldAfter("the cat ", 0, 8)((manager, paneId) =>
      typed("teh").traverse(manager.applyEvent) >> manager.setCursorPosition(paneId, 0, 5)
    )
    held shouldBe WordInProgress.Idle
  }

  "An undo or redo that leaves the caret in a misspelled word" should "not hold it" in {
    val (bufferId, typing) = heldAfter("the cat teh", 0, 11)((manager, _) => manager.applyEvent(InsertChar('x')))
    typing shouldBe WordInProgress.Held(HeldWord(bufferId, 0, 8, 12))
    val (_, undone) =
      heldAfter("the cat teh", 0, 11)((manager, _) => List(InsertChar('x'), Undo).traverse(manager.applyEvent).void)
    undone shouldBe WordInProgress.Idle
    val (_, redone) = heldAfter("the cat teh", 0, 11)((manager, _) =>
      List(InsertChar('x'), Undo, Redo).traverse(manager.applyEvent).void
    )
    redone shouldBe WordInProgress.Idle
  }
