package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.*
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The menu bar's row, or a drawn title bar's, is the window's own: a right press on it opens no editor context menu,
  * so the window system's menu that an SDL window opens there is the only one.
  */
class MenuBarRowSecondaryClickSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private def rightPressedAt(row: Int, titleBar: TitleBarState): AppState =
    val sm: StateManager = createStateManager("MenuBarRowSecondaryClickSpec", initialConfig = AppConfig.default)
    val bufferId         = sm.createBuffer("hello\nworld", None).unsafeRunSync()
    sm.setBufferForPane(PaneId(0), bufferId).unsafeRunSync()
    sm.updateState(state =>
      state.copy(runtime =
        state.runtime.copy(
          menuBar = MenuBarState(MenuBarState.Presence.Always, titles = List("File")),
          titleBar = titleBar
        )
      )
    ).unsafeRunSync()
    sm.applyEvent(ResizeEvent(ViewportSize(80, 24))).unsafeRunSync()
    sm.applyEvent(MouseClick(30, row, button = MouseButton.Secondary)).unsafeRunSync()
    sm.getCurrentState.unsafeRunSync()

  "A right press on a drawn title bar" should "open no context menu" in {
    rightPressedAt(row = 0, TitleBarState(drawn = true)).contextMenuSurface shouldBe None
  }

  "A right press on the menu bar" should "open no context menu" in {
    rightPressedAt(row = 0, TitleBarState()).contextMenuSurface shouldBe None
  }

  "A right press on the document beneath the bar" should "still open the editor's context menu" in {
    rightPressedAt(row = 3, TitleBarState(drawn = true)).contextMenuSurface should not be None
  }
