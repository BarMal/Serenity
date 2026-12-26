package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{NoticePlacement, NoticeTint}
import com.serenity.keystroke.events.RunCommand
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{LayoutEngine, LayoutRect, ViewportSize}
import com.serenity.ui.renderer.NoticeTinting
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The key hint and the queue count end at the strip's right edge in the window too, where the text is not on a cell
  * grid (#2570 item 9, owner review 4): the last inked pixel of each lies within a few pixels of the content edge.
  */
class NoticeRightEdgeRenderSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val viewport = ViewportSize(120, 34)
  private val metrics  = UiScenarioEnvironment().cellMetrics

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New sbt workspace detected, would you like to import the build?",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now", "Don't ask again")))
  )

  private def render(notices: List[Notice], focus: Boolean): (ScenarioFrame, LayoutRect) =
    val driver = acquire(
      UiScenarioDriver
        .create("edge", UiScenarioEnvironment(viewport = viewport), artifactDirectory = None)
    )
      .unsafeRunSync()
    driver
      .updateState { (state: AppState) =>
        val config = state.persisted.config
          .withNoticePlacement(NoticePlacement.Bottom)
          .withoutStatusLine
          .withNoticeAccentBar(false)
        notices.foldLeft(state.copy(persisted = state.persisted.copy(config = config)))((current, notice) =>
          NoticeReducer.shown(current, notice, 0L)
        )
      }
      .unsafeRunSync()
    if focus then driver.dispatch(RunCommand("focus-notice")).unsafeRunSync()
    val frame = driver.renderFrame("edge").unsafeRunSync()
    val rect = LayoutEngine
      .calculateLayout(driver.state.unsafeRunSync(), viewport)
      .cornerOverlayStack
      .headOption
      .map(_._2)
      .getOrElse(fail("no strip was placed"))
    (frame, rect)

  private def distance(a: RenderColor, b: RenderColor): Int =
    math.abs(a.red - b.red) + math.abs(a.green - b.green) + math.abs(a.blue - b.blue)

  /** The x of the last inked pixel on content row `row` of the strip, left of its border. */
  private def lastInk(frame: ScenarioFrame, rect: LayoutRect, row: Int): Int =
    val background = NoticeTinting.background(Theme.dark, NoticeLevel.Info, NoticeTint.Subtle)
    val top        = (rect.y + 1 + row) * metrics.lineHeight
    val inked = for
      x <- ((rect.right - 2) * metrics.charWidth to metrics.charWidth by -1).iterator
      y <- (top until top + metrics.lineHeight).iterator
      if distance(RenderColor.fromArgb(0xff000000 | frame.pixels.rgbAt(x, y)), background) > 60
    yield x
    inked.nextOption().getOrElse(fail(s"nothing inked on row $row"))

  private def contentEdge(rect: LayoutRect): Int = (rect.right - 2) * metrics.charWidth

  "The focused hint of a question" should "end at the content's right edge" in {
    val (frame, rect) = render(List(question), focus = true)

    lastInk(frame, rect, row = 1) should (be <= contentEdge(rect) and be >= contentEdge(rect) - 6)
  }

  "The queue count" should "end at the content's right edge" in {
    val (frame, rect) =
      render(List(Notice(NoticeLevel.Info, "Saved."), Notice(NoticeLevel.Info, "Again.")), focus = false)

    lastInk(frame, rect, row = 0) should (be <= contentEdge(rect) and be >= contentEdge(rect) - 6)
  }
