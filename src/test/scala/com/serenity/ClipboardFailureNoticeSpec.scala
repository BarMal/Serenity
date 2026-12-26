package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.input.{ClipboardEventSync, ClipboardFailure, SystemClipboard}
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

/** A clipboard that fails is never silent: the text stays in Serenity's own clipboard, and a notice says why. */
class ClipboardFailureNoticeSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val failure = ClipboardFailure.ToolFailed("xclip", "exited with status 1")

  private val broken: SystemClipboard[IO] =
    SystemClipboard(readText = IO.pure(Left(failure)), writeText = _ => IO.pure(Left(failure)))

  private def freshManager(): StateManager =
    acquire(
      StateManager
        .apply(
          LoggerFactory[IO].getLogger(using LoggerName("ClipboardFailureNoticeSpec")),
          dictionaryCache = SharedDictionary.default
        )
    )
      .unsafeRunSync()

  private def notices(manager: StateManager): List[Notice] =
    manager.getCurrentState.unsafeRunSync().runtime.uiSurfaces.toList.collect {
      case UiSurface(_, SurfaceContent.Notice(notice, _), _, _) => notice
    }

  private def withBuffer(manager: StateManager, content: String): BufferId =
    val bufferId = manager.createBuffer(content, None).unsafeRunSync()
    manager.setBufferForPane(PaneId(0), bufferId).unsafeRunSync()
    bufferId

  "A copy the system clipboard refuses" should "keep the text in Serenity's clipboard and say why" in {
    val manager = freshManager()
    withBuffer(manager, "alpha")
    manager.updateState(s => s.copy(runtime = s.runtime.copy(clipboard = Some("alpha")))).unsafeRunSync()

    ClipboardEventSync.afterEvent(Copy, manager, broken).unsafeRunSync()

    manager.getCurrentState.unsafeRunSync().runtime.clipboard shouldBe Some("alpha")
    notices(manager) shouldBe List(ClipboardFailure.copyNotice(failure))
  }

  it should "show one notice for a run of failed copies" in {
    val manager = freshManager()
    withBuffer(manager, "alpha")
    val before = manager.getCurrentState.unsafeRunSync()
    val copied = before.copy(runtime =
      before.runtime.copy(clipboard = Some("alpha"), clipboardExports = before.runtime.clipboardExports + 1)
    )

    ClipboardEventSync.exportIfCopied(before, copied, broken, manager).unsafeRunSync()
    ClipboardEventSync.exportIfCopied(before, copied, broken, manager).unsafeRunSync()

    notices(manager) shouldBe List(ClipboardFailure.copyNotice(failure))
  }

  "A paste the system clipboard refuses" should "paste what was last copied in Serenity and say why" in {
    val manager  = freshManager()
    val bufferId = withBuffer(manager, "world")
    manager.setCursorPosition(PaneId(0), 0, 0).unsafeRunSync()
    manager.updateState(s => s.copy(runtime = s.runtime.copy(clipboard = Some("hello ")))).unsafeRunSync()

    ClipboardEventSync.beforeEvent(Paste, manager, broken).unsafeRunSync()
    manager.applyEvent(Paste).unsafeRunSync()

    manager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).document.content.collect() shouldBe
      "hello world"
    notices(manager) shouldBe List(ClipboardFailure.pasteNotice(failure))
  }
