package com.serenity

import java.nio.file.Path

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.app.AppStartup
import com.serenity.keystroke.events.{Enter, InsertChar}
import com.serenity.session.SessionManager
import com.serenity.state.manager.StateManager
import com.serenity.state.models.AppState
import com.serenity.testkit.{AwaitCondition, ManualDelayClock, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.theme.Theme
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Unsaved edits reach the session once typing pauses (#1904), so a crash before any file save still leaves text for
  * the next launch to restore. A second `StateManager` over the same session root stands in for that next launch.
  */
class EditIdleSessionSaveSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val EditIdle       = 1500.millis
  private val editIdlePolicy = SessionManager.SessionPolicy(saveOnEditIdle = Some(EditIdle))

  // The idle window is waited out on `clock`, which moves only when a scenario advances it: a stalled runner can
  // neither end a pause early nor make typing look paused.
  private def startEditor(
    sessionRoot: Path,
    policy: SessionManager.SessionPolicy,
    clock: ManualDelayClock
  ): IO[StateManager] =
    for
      editor <- acquire(
        StateManager(
          testLogger("EditIdleSessionSaveSpec"),
          policy,
          sessionRootOverride = Some(sessionRoot),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor,
          delayClock = clock
        )
      )
      _ <- AppStartup.initializeState(
        editor,
        editor.sessionStartupInfo,
        Theme.default,
        ViewportSize(80, 24),
        appConfig = com.serenity.config.AppConfig.conventional
      )
      _ <- editor.applyEvent(Enter)
    yield editor

  private def bufferTexts(restored: Option[AppState]): List[String] =
    restored.toList.flatMap(_.persisted.buffers.values.map(_.document.content.toString))

  private val readerLogger = testLogger("EditIdleSessionSaveSpec-reader")

  /** What the session on disk would restore, read without starting an editor. */
  private def savedTexts(sessionRoot: Path): IO[List[String]] =
    val policy = SessionManager.SessionPolicy()
    SessionManager.create(sessionRoot, AppThemeManager.create, readerLogger, policy).loadSession().map(bufferTexts)

  private def restartedTexts(sessionRoot: Path): IO[List[String]] =
    acquire(
      StateManager(
        testLogger("EditIdleSessionSaveSpec-restart"),
        sessionRootOverride = Some(sessionRoot),
        dictionaryCache = SharedDictionary.default,
        layoutMeasurerFor = TestMeasure.layoutMeasurerFor
      )
    )
      .flatMap(_.sessionService.loadSession)
      .map(bufferTexts)

  private val tempSessionRoot: IO[Path] = IO.blocking(TestTemp.directory("edit-idle-session-save"))

  behavior of "Saving the session once edits pause"

  it should "save unsaved text into the session with no file save, so a restart restores it" in {
    val (stillUnsaved, restored) = (for
      sessionRoot  <- tempSessionRoot
      clock        <- ManualDelayClock.create
      editor       <- startEditor(sessionRoot, editIdlePolicy, clock)
      _            <- "draft".toList.traverse_(char => editor.applyEvent(InsertChar(char)))
      _            <- clock.advance(EditIdle)
      _            <- AwaitCondition.awaitValue(savedTexts(sessionRoot))(_.contains("draft"))
      stillUnsaved <- editor.getCurrentState.map(_.persisted.buffers.values.exists(_.hasUnsavedChanges))
      restored     <- restartedTexts(sessionRoot)
    yield (stillUnsaved, restored)).timeout(30.seconds).unsafeRunSync()

    stillUnsaved shouldBe true
    restored should contain("draft")
  }

  it should "not save while typing continues inside the idle window" in {
    val whileTyping = (for
      sessionRoot <- tempSessionRoot
      clock       <- ManualDelayClock.create
      editor      <- startEditor(sessionRoot, editIdlePolicy, clock)
      _ <- "steady".toList.traverse_(char => editor.applyEvent(InsertChar(char)) >> clock.advance(EditIdle / 5))
      typingTexts <- savedTexts(sessionRoot)
      _           <- clock.advance(EditIdle)
      _           <- AwaitCondition.awaitValue(savedTexts(sessionRoot))(_.contains("steady"))
    yield typingTexts).timeout(30.seconds).unsafeRunSync()

    whileTyping.filter(text => text.nonEmpty && "steady".startsWith(text)) shouldBe empty
  }

  it should "save typing that never pauses for the idle window once the policy's bound has passed" in {
    val boundedPolicy = editIdlePolicy.copy(saveOnEditIdleMaxWait = Some(EditIdle * 2))
    val (savedWhileTyping, typedLast) = (for
      sessionRoot <- tempSessionRoot
      clock       <- ManualDelayClock.create
      editor      <- startEditor(sessionRoot, boundedPolicy, clock)
      _ <- "unbroken typing".toList.traverse_(char =>
        editor.applyEvent(InsertChar(char)) >> clock.advance(EditIdle / 5)
      )
      // The bound fell due part-way through the typing; on this clock nothing else can fall due, so what is awaited
      // here is only that save's write finishing, which the typing no longer paces.
      saved <- AwaitCondition.awaitValue(savedTexts(sessionRoot))(_.exists(_.nonEmpty))
      typed <- editor.getCurrentState.map(state => bufferTexts(Some(state)))
    yield (saved, typed)).timeout(30.seconds).unsafeRunSync()

    typedLast should contain("unbroken typing")
    savedWhileTyping.exists(text => text.nonEmpty && "unbroken typing".startsWith(text)) shouldBe true
  }

  it should "not save across a stall in delivering the keys, which is no pause in the typing" in {
    val saved = (for
      sessionRoot <- tempSessionRoot
      clock       <- ManualDelayClock.create
      editor      <- startEditor(sessionRoot, editIdlePolicy, clock)
      _           <- "st".toList.traverse_(char => editor.applyEvent(InsertChar(char)))
      _           <- IO.sleep(EditIdle * 2)
      _           <- "all".toList.traverse_(char => editor.applyEvent(InsertChar(char)))
      texts       <- savedTexts(sessionRoot)
    yield texts).timeout(30.seconds).unsafeRunSync()

    saved.filter(text => text.nonEmpty && "stall".startsWith(text)) shouldBe empty
  }

  it should "bound the interactive policy's wait at five seconds" in {
    SessionManager.SessionPolicy.interactive.saveOnEditIdleMaxWait shouldBe Some(5.seconds)
  }

  it should "leave unsaved edits out of the session when the policy sets no idle window" in {
    val saved = (for
      sessionRoot <- tempSessionRoot
      clock       <- ManualDelayClock.create
      editor      <- startEditor(sessionRoot, SessionManager.SessionPolicy(), clock)
      _           <- "draft".toList.traverse_(char => editor.applyEvent(InsertChar(char)))
      _           <- clock.advance(EditIdle * 2)
      _           <- IO.sleep(EditIdle * 2)
      texts       <- savedTexts(sessionRoot)
    yield texts).timeout(30.seconds).unsafeRunSync()

    saved should not contain "draft"
  }
