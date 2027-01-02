package com.serenity.ui.tui

import com.serenity.keystroke.events.RunCommand

/** File > Settings from the start page draws Settings on the terminal too, rather than taking every key while drawn
  * nowhere.
  */
class TuiStartPageSettingsSpec extends TuiSpec:

  "Settings opened from the start page" should "be drawn on the terminal" in runTuiStartPage {
    for
      _ <- TuiScript(_.stateManager.applyEvent(RunCommand("open-settings")))
      _ <- verifyWithoutCaret("settings over the start page") { screen =>
        screen.containsText("Code or prose mode and panels") shouldBe true
        screen.rowOf("Esc close").isDefined shouldBe true
      }
    yield ()
  }
