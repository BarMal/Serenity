package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{Event, MenuBarAltTapped, ResizeEvent, UnhandledEvent}
import com.serenity.keystroke.translators.PeekOverlayTranslator
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.models.{AppState, MenuBarState, SurfaceContent}
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** The Alt tap through the state manager's own event pipeline, which makes the menus from the live model. */
class StateManagerMenuBarAltTapSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val logger = LoggerFactory[IO].getLogger(using LoggerName("StateManagerMenuBarAltTapSpec"))

  private val hiddenBar = MenuBarState(MenuBarState.Presence.OnAlt, titles = List("File", "Edit"))

  private def afterTaps(count: Int): AppState = after(List.fill(count)(MenuBarAltTapped))

  private def after(events: List[Event]): AppState =
    (for
      stateManager <- acquire(
        StateManager(
          logger,
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      _     <- stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30)))
      _     <- stateManager.updateStateValidated(state => state.copy(runtime = state.runtime.copy(menuBar = hiddenBar)))
      _     <- events.map(stateManager.applyEvent).foldLeft(IO.unit)(_ >> _)
      state <- stateManager.getCurrentState
    yield state).unsafeRunSync()

  "A tap of Alt" should "open the first menu with the model's File items in it" in {
    val after = afterTaps(1)
    after.runtime.menuBar.open shouldBe Some(0)
    val items = after.contextMenuSurface.map(_.content).collect { case SurfaceContent.ContextMenu(menu) => menu.items }
    items.map(_.nonEmpty) shouldBe Some(true)
  }

  "A second tap of Alt" should "close it and hide the bar" in {
    val after = afterTaps(2)
    after.runtime.menuBar.shown shouldBe false
    after.contextMenuSurface shouldBe None
  }

  "Alt and E, which the keymap leaves to the menus" should "open the Edit menu" in {
    val altE =
      UnhandledEvent(KeyStrokeInfo(InputKey.Character, Some('e'), Set(Modifier.Alt)), new PeekOverlayTranslator())
    after(List(altE)).runtime.menuBar.open shouldBe Some(1)
  }
