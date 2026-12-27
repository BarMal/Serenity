package com.serenity

import java.nio.file.Path

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{NoticePlacement, NoticeTint, StatusLinePlacement}
import com.serenity.keystroke.events.RunCommand
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The notice strip through the real GUI renderer, for every kind of notice, at the top and at the bottom, dark and
  * light (#2570 item 9). With `NOTICE_SCREENSHOTS_DIR=<dir>` set, each frame is also written there as a PNG so the
  * design can be looked at; the assertions hold either way.
  */
class NoticeStripScreenshotSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val directory = sys.env.get("NOTICE_SCREENSHOTS_DIR").map(Path.of(_))

  private val restored = Notice(NoticeLevel.Info, "Session restored.")
  private val warning  = Notice(NoticeLevel.Warning, "Couldn't back up this session: permission denied.")
  private val error = Notice(NoticeLevel.Error, "Couldn't save notes.md: the disk is full.", hint = Some("esc dismiss"))

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New sbt workspace detected, would you like to import the build?",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now", "Don't ask again")))
  )

  private val long = Notice(
    NoticeLevel.Warning,
    "The language server for Scala stopped three times in a minute and was not restarted: its log, in the logs folder, " +
      "names the last request it handled, and starting it again from the command palette will try once more.",
    hint = Some("esc dismiss")
  )

  private def drawn(frame: ScenarioFrame): String = frame.evidence.drawnText.map(_.text).mkString(" ")

  private def configured(placement: NoticePlacement, statusLine: Boolean, tint: NoticeTint, bar: Boolean)(
    state: AppState
  ): AppState =
    val placed = state.persisted.config.withNoticePlacement(placement).withNoticeTint(tint).withNoticeAccentBar(bar)
    val config =
      if statusLine then placed.withStatusLinePlacement(StatusLinePlacement.Pinned) else placed.withoutStatusLine
    state.copy(persisted = state.persisted.copy(config = config))

  private def show(notices: Notice*)(state: AppState): AppState =
    notices.foldLeft(state)((current, notice) => NoticeReducer.shown(current, notice, 0L))

  final private case class Scene(
      name: String,
      notices: List[Notice],
      statusLine: Boolean,
      focus: Boolean,
      expect: String,
      tint: NoticeTint = NoticeTint.Subtle,
      bar: Boolean = true,
      bottomOnly: Boolean = false
  )

  private val scenes = List(
    Scene("a-info", List(restored), statusLine = false, focus = false, expect = "Session restored."),
    Scene("b-warning", List(warning), statusLine = false, focus = false, expect = "permission denied."),
    Scene("b-error", List(error), statusLine = false, focus = false, expect = "the disk is full."),
    Scene("c-question", List(question), statusLine = false, focus = false, expect = "F6 to answer"),
    Scene("d-question-focused", List(question), statusLine = false, focus = true, expect = "esc dismiss"),
    Scene("e-two-notices", List(restored, warning), statusLine = false, focus = false, expect = "+1 more"),
    Scene("f-long-message", List(long), statusLine = false, focus = false, expect = "The language server for Scala"),
    Scene("g-status-line-info", List(restored), statusLine = true, focus = false, expect = "Session restored."),
    Scene("g-status-line-question", List(question), statusLine = true, focus = false, expect = "F6 to answer")
  ) ++ (for
    (level, notice) <- List("info" -> restored, "warning" -> warning, "error" -> error)
    (variant, tint, bar) <- List(
      ("off", NoticeTint.Off, false),
      ("subtle", NoticeTint.Subtle, false),
      ("strong", NoticeTint.Strong, false),
      ("bar", NoticeTint.Off, true),
      ("subtle-bar", NoticeTint.Subtle, true)
    )
  yield Scene(
    s"h-tint-$level-$variant",
    List(notice),
    statusLine = false,
    focus = false,
    expect = notice.message,
    tint = tint,
    bar = bar,
    bottomOnly = true
  ))

  for
    theme     <- List("dark", "light")
    placement <- NoticePlacement.values.toList
    scene     <- scenes
    if !scene.bottomOnly || placement == NoticePlacement.Bottom
  do
    s"The ${placement.configKey} notice strip, $theme, ${scene.name}" should "paint without a layout violation" in {
      val environment = UiScenarioEnvironment(viewport = ViewportSize(120, 34), deviceScale = 2.0, themeName = theme)
      val driver = acquire(
        UiScenarioDriver
          .create(
            s"notice-strip-${placement.configKey}-$theme-${scene.name}",
            environment,
            artifactDirectory = directory
          )
      )
        .unsafeRunSync()
      driver.updateState(configured(placement, scene.statusLine, scene.tint, scene.bar)).unsafeRunSync()
      driver.updateState(show(scene.notices*)).unsafeRunSync()
      if scene.focus then driver.dispatch(RunCommand("focus-notice")).unsafeRunSync()

      val frame = driver.renderFrame(s"strip-${placement.configKey}-$theme-${scene.name}").unsafeRunSync()

      drawn(frame) should include(scene.expect)
      frame.evidence.layoutViolations shouldBe empty
    }
