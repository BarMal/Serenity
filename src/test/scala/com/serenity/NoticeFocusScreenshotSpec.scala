package com.serenity

import java.nio.file.Path

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.RunCommand
import com.serenity.rope.Balance
import com.serenity.state.models.{Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A question notice through the real GUI renderer, before and after it is focused. With `NOTICE_SCREENSHOTS_DIR=<dir>`
  * set, each frame is also written there as a PNG so the change can be compared; the assertions hold either way.
  */
class NoticeFocusScreenshotSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val directory = sys.env.get("NOTICE_SCREENSHOTS_DIR").map(Path.of(_))

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New sbt workspace detected, would you like to import the build?",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now", "Don't ask again")))
  )

  for theme <- List("dark", "light") do
    s"A question notice in the $theme theme" should "paint the key that focuses it, then the keys that answer it" in {
      val environment = UiScenarioEnvironment(viewport = ViewportSize(120, 34), deviceScale = 2.0, themeName = theme)
      val driver =
        acquire(UiScenarioDriver.create("notice", environment, artifactDirectory = directory)).unsafeRunSync()
      driver.updateState(NoticeReducer.shown(_, question, 0L)).unsafeRunSync()

      val before = driver.renderFrame(s"gui-$theme-unfocused").unsafeRunSync()
      driver.dispatch(RunCommand("focus-notice")).unsafeRunSync()
      val after = driver.renderFrame(s"gui-$theme-focused").unsafeRunSync()

      before.evidence.drawnText.map(_.text).mkString(" ") should include("F6 to answer")
      after.evidence.drawnText.map(_.text).mkString(" ") should include("esc dismiss")
      after.evidence.drawnText.map(_.text).mkString(" ") should not include "F6 to answer"
      before.evidence.layoutViolations shouldBe empty
      after.evidence.layoutViolations shouldBe empty
    }
