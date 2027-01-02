package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfig
import com.serenity.config.AppConfigOps.*
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.{LayoutRect, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Settings opens where the palette was, at its width, and shrinks to its results as the palette does. */
class SettingsPlacementSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  // Tall enough that the palette's eight two-line choices fit below the caret rather than being clamped to the top.
  private val environment = UiScenarioEnvironment(viewport = ViewportSize(120, 60))

  private def driver(config: AppConfig = AppConfig.default): UiScenarioDriver =
    acquire(UiScenarioDriver.create("settings-placement", environment, initialConfig = config)).unsafeRunSync()

  private def dispatch(d: UiScenarioDriver, events: Event*): Unit = events.foreach(e => d.dispatch(e).unsafeRunSync())
  private def typed(text: String): Seq[Event]                     = text.map(InsertChar(_))

  private def rects(d: UiScenarioDriver, name: String): List[LayoutRect] =
    d.renderFrame(name).unsafeRunSync().evidence.surfaceRects.values.toList

  private def onlyRect(d: UiScenarioDriver, name: String): LayoutRect =
    rects(d, name) match
      case rect :: Nil => rect
      case other       => fail(s"expected one surface, got $other")

  private def sameSpot(a: LayoutRect, b: LayoutRect) = (a.x, a.y, a.width) shouldBe (b.x, b.y, b.width)

  "Settings opened from the palette" should "take the palette's place and width" in {
    val d = driver()
    dispatch(d, ToggleCommandRunner)
    dispatch(d, typed("settings")*)
    val palette = onlyRect(d, "palette")
    dispatch(d, Enter)

    sameSpot(onlyRect(d, "settings"), palette)
  }

  "Settings opened by its own command" should "go where the palette would open" in {
    val fromPalette = driver()
    dispatch(fromPalette, ToggleCommandRunner)
    val palette = onlyRect(fromPalette, "palette")

    val d = driver()
    dispatch(d, RunCommand("open-settings"))

    sameSpot(onlyRect(d, "settings"), palette)
  }

  "Settings" should "shrink to the results it finds, as the palette does" in {
    val d = driver()
    dispatch(d, RunCommand("open-settings"))
    val root = onlyRect(d, "root")
    dispatch(d, typed("corner")*)
    val found = onlyRect(d, "found")

    found.height should be < root.height
    (found.x, found.y, found.width) shouldBe (root.x, root.y, root.width)
  }

  it should "use the cursor gap someone has set, as the palette does" in {
    val config      = AppConfig.default.withCommandRunnerCursorGapRows(Some(3.0))
    val fromPalette = driver(config)
    dispatch(fromPalette, ToggleCommandRunner)
    val palette = onlyRect(fromPalette, "palette")

    val d = driver(config)
    dispatch(d, RunCommand("open-settings"))

    sameSpot(onlyRect(d, "settings"), palette)
  }

  "Near the bottom, Settings and the palette" should "open on the same side, whatever the results" in {
    val lines       = Seq.fill(50)(Enter)
    val fromPalette = driver()
    dispatch(fromPalette, lines*)
    dispatch(fromPalette, ToggleCommandRunner)
    val palette = onlyRect(fromPalette, "palette")

    val d = driver()
    dispatch(d, lines*)
    dispatch(d, RunCommand("open-settings"))
    val root = onlyRect(d, "root")
    dispatch(d, typed("corner")*)
    val found = onlyRect(d, "found")

    // Below the caret they share a top edge; above it, a bottom edge.
    val below = palette.y == root.y && root.y == found.y
    val above = palette.bottom == root.bottom && root.bottom == found.bottom
    withClue(s"palette $palette, root $root, found $found") {
      (below || above) shouldBe true
    }
  }

  "Settings with no editor cursor" should "go where the palette goes" in {
    val fromPalette = driver()
    dispatch(fromPalette, RunCommand("close"), ToggleCommandRunner)
    val palette = rects(fromPalette, "palette").map(rect => (rect.x, rect.y, rect.width))

    val d = driver()
    dispatch(d, RunCommand("close"), RunCommand("open-settings"))

    rects(d, "settings").map(rect => (rect.x, rect.y, rect.width)) shouldBe palette
  }
