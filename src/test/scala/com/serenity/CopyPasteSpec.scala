package com.serenity

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{EditingStateFixtures, ReleasesStateManagers, SharedDictionary}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

class CopyPasteSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  behavior of "Copy"

  it should "copy the current line text to the clipboard" in new ClipFixture:
    setupBuffer("hello world")

    applyEvent(Copy)

    getClipboard shouldBe Some("hello world")

  it should "not modify the buffer content" in new ClipFixture:
    val bufferId = setupBuffer("untouched")

    applyEvent(Copy)

    getContent(bufferId) shouldBe "untouched"

  it should "not mark the buffer dirty" in new ClipFixture:
    val bufferId = setupBuffer("clean")

    applyEvent(Copy)

    getState.persisted.buffers(bufferId).document.isDirty shouldBe false

  it should "copy the correct line when cursor is on a non-first line" in new ClipFixture:
    setupBuffer("first\nsecond\nthird")
    setCursor(1, 0) // position on "second"

    applyEvent(Copy)

    getClipboard shouldBe Some("second")

  it should "overwrite the clipboard on a second copy" in new ClipFixture:
    setupBuffer("line one")
    applyEvent(Copy)

    setupBuffer("line two")
    applyEvent(Copy)

    getClipboard shouldBe Some("line two")

  it should "copy the active selection instead of the whole line" in new ClipFixture:
    setupBuffer("Hello World Program")
    setSelection(Selection(CursorPosition(0, 6), CursorPosition(0, 11)))

    applyEvent(Copy)

    getClipboard shouldBe Some("World")

  it should "copy a multiline selection exactly" in new ClipFixture:
    setupBuffer("alpha\nbeta\ngamma")
    setSelection(Selection(CursorPosition(0, 2), CursorPosition(1, 2)))

    applyEvent(Copy)

    getClipboard shouldBe Some("pha\nbe")

  it should "copy all active selections in order when multiple selections are present" in new ClipFixture:
    setupBuffer("alpha beta gamma")
    setSelections(
      List(
        Selection(CursorPosition(0, 0), CursorPosition(0, 5)),
        Selection(CursorPosition(0, 11), CursorPosition(0, 16))
      )
    )

    applyEvent(Copy)

    getClipboard shouldBe Some("alpha\ngamma")

  it should "copy the current line for every distinct cursor line when multiple cursors are present" in new ClipFixture:
    setupBuffer("alpha\nbeta\ngamma")
    setCursors(List(CursorPosition(0, 1), CursorPosition(2, 3)))

    applyEvent(Copy)

    getClipboard shouldBe Some("alpha\ngamma")

  behavior of "Paste"

  it should "insert clipboard content at the cursor position" in new ClipFixture:
    val bufferId = setupBuffer("world")
    setCursor(0, 0)

    getState // warm up
    stateManager
      .updateState(state => state.copy(runtime = state.runtime.copy(clipboard = Some("hello "))))
      .unsafeRunSync()
    applyEvent(Paste)

    getContent(bufferId) shouldBe "hello world"

  it should "be a no-op when clipboard is empty" in new ClipFixture:
    val bufferId = setupBuffer("unchanged")

    applyEvent(Paste)

    getContent(bufferId) shouldBe "unchanged"

  it should "advance the cursor past the pasted text" in new ClipFixture:
    setupBuffer("")
    stateManager.updateState(state => state.copy(runtime = state.runtime.copy(clipboard = Some("hi")))).unsafeRunSync()

    applyEvent(Paste)

    getCursor.column shouldBe 2

  it should "replace the active selection when pasting" in new ClipFixture:
    val bufferId = setupBuffer("Hello World Program")
    setSelection(Selection(CursorPosition(0, 6), CursorPosition(0, 11)))
    stateManager
      .updateState(state => state.copy(runtime = state.runtime.copy(clipboard = Some("Universe"))))
      .unsafeRunSync()

    applyEvent(Paste)

    getContent(bufferId) shouldBe "Hello Universe Program"
    getCursor shouldBe CursorPosition(0, 14)
    getState.persisted.buffers(bufferId).primarySelection shouldBe None

  it should "place the cursor at the true multiline insertion end after paste" in new ClipFixture:
    val bufferId = setupBuffer("alpha\nomega")
    setCursor(0, 5)
    stateManager
      .updateState(state => state.copy(runtime = state.runtime.copy(clipboard = Some("\nbeta\ngamma"))))
      .unsafeRunSync()

    applyEvent(Paste)

    getContent(bufferId) shouldBe "alpha\nbeta\ngamma\nomega"
    getCursor shouldBe CursorPosition(2, 5)

  behavior of "Cut"

  it should "copy the current line to the clipboard" in new ClipFixture:
    setupBuffer("cut me")

    applyEvent(Cut)

    getClipboard shouldBe Some("cut me")

  it should "remove the current line from the buffer" in new ClipFixture:
    val bufferId = setupBuffer("remove this\nkeep this")
    setCursor(0, 0)

    applyEvent(Cut)

    getContent(bufferId) shouldBe "keep this"

  it should "mark the buffer dirty" in new ClipFixture:
    val bufferId = setupBuffer("to cut")

    applyEvent(Cut)

    getState.persisted.buffers(bufferId).document.isDirty shouldBe true

  it should "cut the active selection instead of the whole line" in new ClipFixture:
    val bufferId = setupBuffer("Hello World Program")
    setSelection(Selection(CursorPosition(0, 6), CursorPosition(0, 11)))

    applyEvent(Cut)

    getClipboard shouldBe Some("World")
    getContent(bufferId) shouldBe "Hello  Program"
    getCursor shouldBe CursorPosition(0, 6)
    getState.persisted.buffers(bufferId).primarySelection shouldBe None

  it should "cut a multiline selection and join the remaining text" in new ClipFixture:
    val bufferId = setupBuffer("alpha\nbeta\ngamma")
    setSelection(Selection(CursorPosition(0, 2), CursorPosition(1, 2)))

    applyEvent(Cut)

    getClipboard shouldBe Some("pha\nbe")
    getContent(bufferId) shouldBe "alta\ngamma"
    getCursor shouldBe CursorPosition(0, 2)
    getState.persisted.buffers(bufferId).primarySelection shouldBe None

  it should "cut all active selections when multiple selections are present" in new ClipFixture:
    val bufferId = setupBuffer("alpha beta gamma")
    setSelections(
      List(
        Selection(CursorPosition(0, 0), CursorPosition(0, 5)),
        Selection(CursorPosition(0, 11), CursorPosition(0, 16))
      )
    )

    applyEvent(Cut)

    getClipboard shouldBe Some("alpha\ngamma")
    getContent(bufferId) shouldBe " beta "
    getState.persisted.buffers(bufferId).allSelections shouldBe Nil
    getState.persisted.buffers(bufferId).editing.cursorPositions shouldBe List(
      CursorPosition(0, 0),
      CursorPosition(0, 6)
    )

  it should "cut the current line for every distinct cursor line when multiple cursors are present" in new ClipFixture:
    val bufferId = setupBuffer("alpha\nbeta\ngamma\ndelta")
    setCursors(List(CursorPosition(0, 1), CursorPosition(2, 2)))

    applyEvent(Cut)

    getClipboard shouldBe Some("alpha\ngamma")
    getContent(bufferId) shouldBe "beta\ndelta"
    getState.persisted.buffers(bufferId).editing.cursorPositions shouldBe List(
      CursorPosition(0, 0),
      CursorPosition(1, 0)
    )

  it should "round-trip: cut then paste restores the line" in new ClipFixture:
    val bufferId = setupBuffer("original")
    setCursor(0, 0)

    applyEvent(Cut)
    getContent(bufferId) shouldBe ""

    applyEvent(Paste)
    getContent(bufferId) shouldBe "original\n"

  it should "move a line: cut it, then paste it above another line" in new ClipFixture:
    val bufferId = setupBuffer("first\nsecond\nthird")
    setCursor(0, 2)

    applyEvent(Cut)
    setCursor(1, 3)
    applyEvent(Paste)

    getContent(bufferId) shouldBe "second\nfirst\nthird"
    getCursor shouldBe CursorPosition(2, 3)

  it should "paste a copied line above the caret line when copied with no selection" in new ClipFixture:
    val bufferId = setupBuffer("first\nsecond")
    setCursor(1, 4)

    applyEvent(Copy)
    setCursor(0, 1)
    applyEvent(Paste)

    getContent(bufferId) shouldBe "second\nfirst\nsecond"
    getCursor shouldBe CursorPosition(1, 1)

  trait ClipFixture:

    val stateManager: StateManager = acquire(
      StateManager
        .apply(
          LoggerFactory[IO].getLogger(using LoggerName("CopyPasteSpec")),
          dictionaryCache = SharedDictionary.default
        )
    )
      .unsafeRunSync()

    private val activePaneId   = AtomicReference[PaneId](PaneId(0))
    private val activeBufferId = AtomicReference[BufferId](BufferId(0))

    def setupBuffer(content: String): BufferId =
      val bufferId = stateManager.createBuffer(content, None).unsafeRunSync()
      val state    = stateManager.getCurrentState.unsafeRunSync()
      activePaneId.set(state.persisted.layout.editorPanes.keys.head)
      activeBufferId.set(bufferId)
      stateManager.setBufferForPane(activePaneId.get(), bufferId).unsafeRunSync()
      bufferId

    def setCursor(line: Int, col: Int): Unit =
      stateManager.setCursorPosition(activePaneId.get(), line, col).unsafeRunSync()

    def setSelection(selection: Selection): Unit =
      stateManager
        .updateState { state =>
          state.copy(persisted =
            state.persisted.copy(buffers =
              state.persisted.buffers.updated(
                activeBufferId.get(),
                state.persisted
                  .buffers(activeBufferId.get())
                  .copy(editing =
                    EditingStateFixtures(
                      cursors = List(selection.start),
                      selection = Some(selection)
                    )
                  )
              )
            )
          )
        }
        .unsafeRunSync()

    def setSelections(selections: List[Selection]): Unit =
      val primary = selections.head
      stateManager
        .updateState { state =>
          state.copy(persisted =
            state.persisted.copy(buffers =
              state.persisted.buffers.updated(
                activeBufferId.get(),
                state.persisted
                  .buffers(activeBufferId.get())
                  .copy(editing =
                    EditingStateFixtures(
                      cursors = selections.map(_.focus),
                      selection = Some(primary),
                      selections = selections
                    )
                  )
              )
            )
          )
        }
        .unsafeRunSync()

    def setCursors(cursors: List[CursorPosition]): Unit =
      stateManager
        .updateState { state =>
          state.copy(persisted =
            state.persisted.copy(buffers =
              state.persisted.buffers.updated(
                activeBufferId.get(),
                state.persisted
                  .buffers(activeBufferId.get())
                  .copy(editing =
                    EditingStateFixtures(
                      cursors = cursors,
                      selection = None,
                      selections = Nil
                    )
                  )
              )
            )
          )
        }
        .unsafeRunSync()

    def applyEvent(event: Event): Unit =
      stateManager.applyEvent(event).unsafeRunSync()

    def getState: AppState =
      stateManager.getCurrentState.unsafeRunSync()

    def getContent(bufferId: BufferId): String =
      getState.persisted.buffers.get(bufferId).map(_.document.content.collect()).getOrElse("")

    def getClipboard: Option[String] =
      getState.runtime.clipboard

    def getCursor: CursorPosition =
      getState.activeCursorPosition.getOrElse(CursorPosition(0, 0))
