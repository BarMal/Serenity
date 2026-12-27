package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{NoticePlacement, NoticeTint}
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Notice, NoticeLevel}
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{LayoutEngine, ViewportSize}
import com.serenity.ui.renderer.NoticeTinting
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The tint and the accent bar, as pixels from the real renderer (#2570 item 9, owner addition 8). */
class NoticeTintRenderSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val viewport = ViewportSize(100, 30)
  private val metrics  = UiScenarioEnvironment().cellMetrics

  private def pixel(frame: ScenarioFrame, x: Int, y: Int): RenderColor =
    RenderColor.fromArgb(0xff000000 | frame.pixels.rgbAt(x, y))

  private def distance(a: RenderColor, b: RenderColor): Int =
    math.abs(a.red - b.red) + math.abs(a.green - b.green) + math.abs(a.blue - b.blue)

  private def render(
    level: NoticeLevel,
    tint: NoticeTint,
    bar: Boolean
  ): (ScenarioFrame, com.serenity.ui.layout.LayoutRect) =
    val driver = acquire(
      UiScenarioDriver
        .create("tint", UiScenarioEnvironment(viewport = viewport), artifactDirectory = None)
    )
      .unsafeRunSync()
    driver
      .updateState { (state: AppState) =>
        val config = state.persisted.config
          .withNoticePlacement(NoticePlacement.Bottom)
          .withoutStatusLine
          .withNoticeTint(tint)
          .withNoticeAccentBar(bar)
        NoticeReducer.shown(
          state.copy(persisted = state.persisted.copy(config = config)),
          Notice(level, "Saved."),
          0L
        )
      }
      .unsafeRunSync()
    val frame = driver.renderFrame("tint").unsafeRunSync()
    val state = driver.state.unsafeRunSync()
    val rect = LayoutEngine
      .calculateLayout(state, viewport)
      .cornerOverlayStack
      .headOption
      .map(_._2)
      .getOrElse(fail("no strip was placed"))
    (frame, rect)

  // A cell of empty strip, at the right of the one line of text.
  private def emptyArea(rect: com.serenity.ui.layout.LayoutRect): (Int, Int) =
    ((rect.right - 6) * metrics.charWidth, (rect.y + 1) * metrics.lineHeight + metrics.lineHeight / 2)

  "A strip" should "be painted in the panel's background with the tint off" in {
    val (frame, rect) = render(NoticeLevel.Error, NoticeTint.Off, bar = false)
    val (x, y)        = emptyArea(rect)

    distance(pixel(frame, x, y), Theme.dark.panel.background) should be <= 6
  }

  it should "be painted in its level's tint when tinted" in {
    for level <- NoticeLevel.values; tint <- List(NoticeTint.Subtle, NoticeTint.Strong) do
      val (frame, rect) = render(level, tint, bar = false)
      val (x, y)        = emptyArea(rect)
      withClue(s"$level $tint: ")(
        distance(pixel(frame, x, y), NoticeTinting.background(Theme.dark, level, tint)) should be <= 6
      )
  }

  it should "show a stronger tint further from the panel than a subtle one" in {
    val (subtle, rect) = render(NoticeLevel.Warning, NoticeTint.Subtle, bar = false)
    val (strong, _)    = render(NoticeLevel.Warning, NoticeTint.Strong, bar = false)
    val (x, y)         = emptyArea(rect)

    distance(pixel(strong, x, y), Theme.dark.panel.background) should be >
      distance(pixel(subtle, x, y), Theme.dark.panel.background)
  }

  "The accent bar" should "paint the level's hue down the left edge when on, and not when off" in {
    for level <- NoticeLevel.values do
      val (withBar, rect) = render(level, NoticeTint.Off, bar = true)
      val (without, _)    = render(level, NoticeTint.Off, bar = false)
      val x               = rect.x * metrics.charWidth + 3
      val y               = (rect.y + 1) * metrics.lineHeight + metrics.lineHeight / 2

      withClue(s"$level: ") {
        distance(pixel(withBar, x, y), NoticeTinting.hue(Theme.dark, level)) should be <= 6
        distance(pixel(without, x, y), NoticeTinting.hue(Theme.dark, level)) should be > 6
      }
  }
