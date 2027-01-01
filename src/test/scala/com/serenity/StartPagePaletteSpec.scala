package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Focus, SurfaceId}
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.{LayoutRect, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** On the start page there is no caret to open below, so Settings (File > Settings) is centred across the window with
  * its top a fifth of the way down, rather than taking the keyboard while drawn nowhere.
  */
class StartPagePaletteSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val viewport = ViewportSize(120, 60)

  private def onStartPage(): UiScenarioDriver =
    val d = acquire(UiScenarioDriver.create("start-page-palette", UiScenarioEnvironment(viewport = viewport)))
      .unsafeRunSync()
    (d.dispatch(RunCommand("return-to-start-page")) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    val state = d.state.unsafeRunSync()
    withClue("the real start page, with no editor behind it: ") {
      state.startPageSurface.isDefined shouldBe true
      state.persisted.layout.activeEditorPaneId shouldBe None
    }
    d

  private def focusedSurface(state: AppState): SurfaceId =
    state.persisted.focus match
      case Focus.Surface(id) => id
      case other             => fail(s"expected a surface to have the keyboard, got $other")

  /** The rect of the surface holding the keyboard, as laid out and drawn. */
  private def drawnFocusedRect(d: UiScenarioDriver, name: String): LayoutRect =
    val frame   = d.renderFrame(name).unsafeRunSync()
    val focused = focusedSurface(d.state.unsafeRunSync())
    frame.evidence.surfaceRects.getOrElse(focused, fail(s"$focused has the keyboard but was not laid out"))

  private def centredAFifthDown(rect: LayoutRect): Unit =
    withClue(s"$rect in $viewport: ") {
      rect.y shouldBe viewport.height / 5
      (rect.x - (viewport.width - rect.x - rect.width)).abs should be <= 1
    }

  "Settings opened from the start page" should "be laid out and drawn, centred a fifth of the way down" in {
    val d = onStartPage()
    d.dispatch(RunCommand("open-settings")).unsafeRunSync()

    centredAFifthDown(drawnFocusedRect(d, "start-page-settings"))
  }
