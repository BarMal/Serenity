package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** A middle click pastes the primary selection where it lands (#3143), as Linux editors do: the caret goes to the
  * click, then the text goes in, and the clipboard Ctrl+V pastes is left alone.
  */
class MiddleClickPasteSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  // At 80x24 with two buffers open, row 4 lands on this three-line buffer's line 1 and column 6 on its column 1.
  private val onLine1Column1 = MouseClick(6, 4, button = MouseButton.Middle)

  private def inEditor(content: String): (StateManager, BufferId) =
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val sm = own(
      StateManager(
        LoggerFactory[IO].getLogger(using LoggerName("MiddleClickPasteSpec")),
        dictionaryCache = SharedDictionary.default,
        initialConfig = com.serenity.ChromeOn.config,
        layoutMeasurerFor = TestMeasure.layoutMeasurerFor
      )
    )
    val bufferId = sm.createBuffer(content, None).unsafeRunSync()
    sm.setBufferForPane(PaneId(0), bufferId).unsafeRunSync()
    sm.applyEvent(ResizeEvent(ViewportSize(80, 24))).unsafeRunSync()
    (sm, bufferId)

  private def textOf(sm: StateManager, bufferId: BufferId): String =
    sm.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).document.content.collect()

  "A middle click with a primary selection" should "move the caret to the click and paste the text there" in {
    val (sm, bufferId) = inEditor("aaaa\nbbbb\ncccc")

    sm.applyEvent(PrimaryPaste(onLine1Column1, "XY")).unsafeRunSync()

    val buffer = sm.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    (buffer.document.content.collect(), buffer.editing.cursorPositions) shouldBe
      ("aaaa\nbXYbbb\ncccc", List(CursorPosition(1, 3)))
  }

  it should "leave the clipboard, its history and the clipboard export count as they were" in {
    val (sm, _) = inEditor("aaaa\nbbbb\ncccc")
    sm.applyEvent(SelectAll).unsafeRunSync()
    sm.applyEvent(Copy).unsafeRunSync()
    val before = sm.getCurrentState.unsafeRunSync().runtime

    sm.applyEvent(PrimaryPaste(onLine1Column1, "XY")).unsafeRunSync()

    val after = sm.getCurrentState.unsafeRunSync().runtime
    (after.clipboard, after.clipboardHistory, after.clipboardExports) shouldBe
      (before.clipboard, before.clipboardHistory, before.clipboardExports)
  }

  it should "replace no selection: the click has already moved the caret off it" in {
    val (sm, bufferId) = inEditor("aaaa\nbbbb\ncccc")
    sm.applyEvent(SelectAll).unsafeRunSync()

    sm.applyEvent(PrimaryPaste(onLine1Column1, "XY")).unsafeRunSync()

    textOf(sm, bufferId) shouldBe "aaaa\nbXYbbb\ncccc"
  }

  it should "be undone in one step" in {
    val (sm, bufferId) = inEditor("aaaa\nbbbb\ncccc")
    sm.applyEvent(PrimaryPaste(onLine1Column1, "XY")).unsafeRunSync()

    sm.applyEvent(Undo).unsafeRunSync()

    textOf(sm, bufferId) shouldBe "aaaa\nbbbb\ncccc"
  }

  "A middle click on an open context menu" should "paste nothing into the buffer underneath" in {
    val (sm, bufferId) = inEditor("aaaa\nbbbb\ncccc")
    sm.applyEvent(MouseClick(18, 2, button = MouseButton.Secondary)).unsafeRunSync()
    sm.getCurrentState.unsafeRunSync().contextMenuSurface should not be empty

    sm.applyEvent(PrimaryPaste(MouseClick(20, 4, button = MouseButton.Middle), "XY")).unsafeRunSync()

    textOf(sm, bufferId) shouldBe "aaaa\nbbbb\ncccc"
  }

  "A middle click on the tab bar" should "paste nothing" in {
    val (sm, bufferId) = inEditor("aaaa\nbbbb\ncccc")

    sm.applyEvent(PrimaryPaste(MouseClick(20, 0, button = MouseButton.Middle), "XY")).unsafeRunSync()

    textOf(sm, bufferId) shouldBe "aaaa\nbbbb\ncccc"
  }

  "A middle click with no primary selection" should "change nothing" in {
    val (sm, bufferId) = inEditor("aaaa\nbbbb\ncccc")
    val before         = sm.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).editing

    sm.applyEvent(onLine1Column1).unsafeRunSync()

    val after = sm.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    (after.document.content.collect(), after.editing) shouldBe ("aaaa\nbbbb\ncccc", before)
  }
