package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.Focus
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The start page's key hints name keys the start page answers, so they show only while it holds the keyboard: under a
  * dialog opened from it those keys go to the dialog.
  */
class StartPageHintsSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val navigateHint = "Navigate"

  private def onStartPage(): UiScenarioDriver =
    val d = acquire(UiScenarioDriver.create("start-page-hints")).unsafeRunSync()
    (d.dispatch(RunCommand("return-to-start-page")) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    d

  private def drawn(d: UiScenarioDriver, name: String): List[String] =
    d.renderFrame(name).unsafeRunSync().evidence.drawnText.map(_.text)

  "The start page" should "show its key hints while it holds the keyboard" in {
    val d = onStartPage()

    drawn(d, "start-page-hints").exists(_.contains(navigateHint)) shouldBe true
  }

  it should "leave them out while a dialog opened from it holds the keyboard" in {
    val d = onStartPage()
    (d.dispatch(RunCommand("open")) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    val focus = d.state.unsafeRunSync().persisted.focus
    withClue(s"the dialog holds the keyboard ($focus): ") {
      focus should not be Focus.Surface(
        d.state.unsafeRunSync().startPageSurface.map(_.id).getOrElse(fail("no start page"))
      )
    }

    val texts = drawn(d, "start-page-under-dialog")
    withClue(texts.mkString(" | "))(texts.exists(_.contains(navigateHint)) shouldBe false)
  }
