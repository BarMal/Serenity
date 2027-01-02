package com.serenity

import scala.concurrent.duration.DurationInt

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.AppState
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.{AwaitCondition, ReleasesStateManagers}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** With no document open -- the start page, or a pane emptied by closing its last document -- the commands that act on
  * a document say so instead of opening a dialog with nothing to act on; those that open or find documents still open.
  */
class NoDocumentCommandsSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private def driverWith(setup: Event): UiScenarioDriver =
    val d = acquire(UiScenarioDriver.create("no-document", UiScenarioEnvironment(viewport = ViewportSize(120, 60))))
      .unsafeRunSync()
    (d.dispatch(setup) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    withClue("no document open: ")(d.state.unsafeRunSync().activeBuffer shouldBe None)
    d

  private val states =
    List("the start page" -> RunCommand("return-to-start-page"), "an emptied pane" -> RunCommand("close"))

  private def after(setup: Event, event: Event): (AppState, AppState) =
    val d      = driverWith(setup)
    val before = d.state.unsafeRunSync()
    (d.dispatch(event) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    (before, d.state.unsafeRunSync())

  /** A notice arrives after the event's own commit, so this waits for one, or for the keyboard to move instead. */
  private def afterRefusal(setup: Event, event: Event): (AppState, AppState) =
    val d      = driverWith(setup)
    val before = d.state.unsafeRunSync()
    d.dispatch(event).unsafeRunSync()
    val settled = AwaitCondition
      .awaitValue(d.state, 5.seconds)(state =>
        NoticeReducer.visible(state).nonEmpty || state.persisted.focus != before.persisted.focus
      )
      .attempt
      .unsafeRunSync()
    (before, settled.getOrElse(d.state.unsafeRunSync()))

  private def noticeMessages(state: AppState): List[String] = NoticeReducer.visible(state).map(_.message)

  private val documentOnly: List[(String, Event)] = List(
    "Find"               -> RunCommand("find"),
    "Find All"           -> RunCommand("find-all"),
    "Replace"            -> RunCommand("replace"),
    "Replace All"        -> RunCommand("replace-all"),
    "Go to Line"         -> RunCommand("goto-line"),
    "Paste from History" -> RunCommand("paste-from-history"),
    "Find"               -> OpenFind,
    "Replace"            -> OpenReplace,
    "Go to Line"         -> OpenGotoLine
  )

  "A command that acts on a document" should "say to open or create one, and keep the keyboard where it was" in {
    val wrong = for
      (where, setup) <- states
      (label, event) <- documentOnly
      (before, state) = afterRefusal(setup, event)
      problem <-
        if state.persisted.focus != before.persisted.focus then
          Some(s"opened something (focus ${state.persisted.focus})")
        else if !noticeMessages(state).contains(s"Open or create a document to use $label.") then
          Some(s"notices were ${noticeMessages(state)}")
        else None
    yield s"$event from $where: $problem"

    wrong shouldBe Nil
  }

  "A command that opens or finds documents" should "still open" in {
    val refused = for
      (where, setup) <- states
      command        <- List("go-to-file", "file-search", "theme-chooser", "open-session", "recover-discarded-text")
      (before, state) = after(setup, RunCommand(command))
      if state.persisted.focus == before.persisted.focus
    yield s"$command from $where"

    refused shouldBe Nil
  }
