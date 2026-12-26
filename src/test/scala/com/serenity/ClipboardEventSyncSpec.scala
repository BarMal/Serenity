package com.serenity

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.input.{ClipboardEventSync, SystemClipboard}
import com.serenity.keystroke.events.{Copy, Paste}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

class ClipboardEventSyncSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  "ClipboardEventSync.beforeEvent" should "import system clipboard text before paste" in new ClipboardFixture:
    val bufferId = setupBuffer("world")
    setCursor(0, 0)
    clipboard.seed("hello ")

    ClipboardEventSync.beforeEvent(Paste, stateManager, clipboard.instance).unsafeRunSync()
    stateManager.applyEvent(Paste).unsafeRunSync()

    getContent(bufferId) shouldBe "hello world"

  it should "leave the internal clipboard unchanged when system clipboard is empty" in new ClipboardFixture:
    setupBuffer("world")
    stateManager.updateState(s => s.copy(runtime = s.runtime.copy(clipboard = Some("existing")))).unsafeRunSync()

    ClipboardEventSync.beforeEvent(Paste, stateManager, clipboard.instance).unsafeRunSync()

    stateManager.getCurrentState.unsafeRunSync().runtime.clipboard shouldBe Some("existing")

  it should "keep a line copy a line across the system clipboard" in new ClipboardFixture:
    val bufferId = setupBuffer("alpha\nbeta")
    setCursor(0, 2)
    stateManager.applyEvent(Copy).unsafeRunSync()
    ClipboardEventSync.afterEvent(Copy, stateManager, clipboard.instance).unsafeRunSync()
    setCursor(1, 1)

    ClipboardEventSync.beforeEvent(Paste, stateManager, clipboard.instance).unsafeRunSync()
    stateManager.applyEvent(Paste).unsafeRunSync()

    getContent(bufferId) shouldBe "alpha\nalpha\nbeta"

  it should "normalise CRLF and CR line endings from the system clipboard to LF" in new ClipboardFixture:
    setupBuffer("world")
    clipboard.seed("a\r\nb\rc")

    ClipboardEventSync.beforeEvent(Paste, stateManager, clipboard.instance).unsafeRunSync()

    stateManager.getCurrentState.unsafeRunSync().runtime.clipboard shouldBe Some("a\nb\nc")

  "ClipboardEventSync.afterEvent" should "export copied text to the system clipboard" in new ClipboardFixture:
    setupBuffer("copied line")

    stateManager.applyEvent(Copy).unsafeRunSync()
    ClipboardEventSync.afterEvent(Copy, stateManager, clipboard.instance).unsafeRunSync()

    clipboard.snapshot shouldBe Some("copied line")

  trait ClipboardFixture:

    val stateManager: StateManager = acquire(
      StateManager
        .apply(
          LoggerFactory[IO].getLogger(using LoggerName("ClipboardEventSyncSpec")),
          dictionaryCache = SharedDictionary.default
        )
    )
      .unsafeRunSync()

    private val paneId = PaneId(0)

    val clipboard: TestClipboard = new TestClipboard

    def setupBuffer(content: String): BufferId =
      val bufferId = stateManager.createBuffer(content, None).unsafeRunSync()
      stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
      bufferId

    def setCursor(line: Int, column: Int): Unit =
      stateManager.setCursorPosition(paneId, line, column).unsafeRunSync()

    def getContent(bufferId: BufferId): String =
      stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).document.content.collect()

  final class TestClipboard:
    private val current = AtomicReference[Option[String]](None)

    def seed(text: String): Unit =
      current.set(Some(text))

    def snapshot: Option[String] =
      current.get()

    val instance: SystemClipboard[IO] = SystemClipboard.infallible(
      read = IO(current.get()),
      write = text => IO(current.set(Some(text)))
    )
