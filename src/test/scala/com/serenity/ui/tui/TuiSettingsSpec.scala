package com.serenity.ui.tui

import TuiScenarios.*

/** Changing settings from the terminal: navigating the surface, toggling an option and seeing the editor change shape
  * underneath it. The controls epic #1103 accepted as inert in cell space are hidden here, and come back -- labelled as
  * inert -- with Show All Settings, so a config file can still be prepared while running headless.
  */
class TuiSettingsSpec extends TuiSpec:

  "the settings surface" should "open from the palette with its groups and navigation hints" in runTui() {
    for
      _ <- openSettings
      _ <- verify("settings root") { screen =>
        screen.containsText("Settings") shouldBe true
        screen.containsText("↑↓ move • Enter open • Esc close") shouldBe true
        screen.containsText("←→ change") shouldBe false
      }
      _ <- verifyState("surface")(current => current.runtime.uiSurfaces should have size 1)
    yield ()
  }

  it should "search within settings and open the matching group" in runTui() {
    for
      _ <- openSettings
      _ <- typeText("density")
      _ <- verify("searched") { screen =>
        screen.containsText("Settings search: density") shouldBe true
        screen.containsText("Interface Layout") shouldBe true
      }
      _ <- enter
      _ <- verify("opened group") { screen =>
        screen.containsText("Settings > Look > Interface Layout") shouldBe true
        screen.containsText("Interface Density") shouldBe true
      }
    yield ()
  }

  "toggling line numbers" should "change the editor's own cells, not just a config flag" in
    runTui(TuiEnvironment.withFile("body text")) {
      for
        before <- settledScreen
        _      <- openSettings
        _      <- typeText("line numbers")
        _      <- enter
        _      <- verify("option row")(screen => screen.containsText("Line Numbers") shouldBe true)
        _      <- arrowRight
        _      <- verifyState("flag")(current => current.persisted.config.surfaceConfig.showLineNumbers shouldBe false)
        _      <- enter
        _      <- dismissSurfaces()
        after  <- settledScreen
      yield
        before.rowText(1).stripTrailing shouldBe " 1 body text"
        after.rowText(1).stripTrailing shouldBe "body text"
    }

  it should "put the gutter back when the option is cycled again" in
    runTui(TuiEnvironment.withFile("body text")) {
      for
        _     <- openSettings
        _     <- typeText("line numbers")
        _     <- enter
        _     <- arrowRight
        _     <- arrowRight
        _     <- verifyState("flag")(current => current.persisted.config.surfaceConfig.showLineNumbers shouldBe true)
        _     <- enter
        _     <- dismissSurfaces()
        after <- settledScreen
      yield after.rowText(1).stripTrailing shouldBe " 1 body text"
    }

  "typography settings" should "be hidden in TUI mode, where no font setting changes a terminal cell" in runTui() {
    for
      _ <- openSettings
      _ <- verify("root groups") { screen =>
        screen.containsText("Look") shouldBe true
        screen.containsText("Typography") shouldBe false
      }
    yield ()
  }

  it should "come back annotated as inert in TUI mode when Show All Settings is on" in runTui(
    // Prose Font is filtered out of the default code-mode settings tree (issue #1297); show everything so this
    // scenario can still exercise it.
    TuiEnvironment.default.withConfig(_.withShowAllSettingsRegardlessOfMode(true))
  ) {
    for
      _ <- openSettings
      _ <- typeText("typography")
      _ <- verify("group listed")(screen => screen.containsText("Typography") shouldBe true)
      _ <- enter
      _ <- verify("annotated") { screen =>
        // Epic #1103's accepted degradation: typography has no effect on a fixed cell grid, so the hint says so.
        screen.containsText("Inert in TUI mode") shouldBe true
        screen.containsText("Prose Font") shouldBe true
      }
    yield ()
  }

  /** The Window Chrome hint is longer than the two-line row's description line, which spans the panel width and does
    * not grow with the terminal -- at 240 columns just as at 200. The annotation therefore has to lead the hint to be
    * legible at all: elision takes the description's tail instead.
    */
  "the window chrome option" should "be reachable with Show All Settings, showing its value and its annotation" in
    runTui(
      TuiEnvironment.default.withViewport(TuiViewport.Wide).withConfig(_.withShowAllSettingsRegardlessOfMode(true))
    ) {
      for
        _ <- openSettings
        _ <- typeText("window chrome")
        _ <- enter
        _ <- verify("option row") { screen =>
          val row = screen.rowOf("Window Chrome").getOrElse(fail("expected the Window Chrome option"))
          screen.rowText(row) should include("Auto")
          screen.rowText(row + 1) should include("Inert in TUI mode")
          screen.rowText(row + 1) should include("…")
        }
      yield ()
    }

  "Escape" should "pop one settings level at a time rather than closing the whole surface" in runTui() {
    for
      _      <- openSettings
      _      <- typeText("line numbers")
      _      <- enter
      nested <- state
      _      <- escape
      _      <- openSurfaces.map(surfaces => surfaces should not be empty)
      _      <- dismissSurfaces()
      _      <- openSurfaces.map(surfaces => surfaces shouldBe empty)
    yield nested.runtime.uiSurfaces should not be empty
  }

  "a setting changed through the palette" should "survive dismissing and reopening the surface" in runTui() {
    for
      _ <- runCommand("toggle line")
      _ <- verifyState("off")(current => current.persisted.config.surfaceConfig.showLineNumbers shouldBe false)
      _ <- openSettings
      _ <- typeText("line numbers")
      _ <- enter
      _ <- verify("value shown as off")(screen => screen.containsText("Line Numbers") shouldBe true)
      _ <- verifyState("still off")(current => current.persisted.config.surfaceConfig.showLineNumbers shouldBe false)
    yield ()
  }
end TuiSettingsSpec
