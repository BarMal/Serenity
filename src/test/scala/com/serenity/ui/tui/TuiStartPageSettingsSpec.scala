package com.serenity.ui.tui

import com.serenity.keystroke.events.RunCommand

/** File > Settings and Ctrl+P from the start page draw on the terminal too, rather than taking every key while drawn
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

  "Ctrl+P on the start page" should "draw the palette on the terminal" in runTuiStartPage {
    for
      _ <- ctrl('p')
      _ <- verifyWithoutCaret("palette over the start page") { screen =>
        screen.containsText("Esc close") shouldBe true
        screen.containsText("Create a new file") shouldBe true
      }
    yield ()
  }
