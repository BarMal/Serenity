package com.serenity

import java.nio.file.Files

import com.serenity.config.*
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class HotkeyConfigSpec extends AnyFlatSpec with Matchers:

  private val editingActions = List(
    HotkeyAction.Find,
    HotkeyAction.Replace,
    HotkeyAction.GoToLine,
    HotkeyAction.SaveAs
  )

  "HotkeyConfig" should "supply conventional Ctrl defaults for core editing workflows on Windows and Linux" in {
    val bindings = HotkeyConfig.defaultBindingsFor("Linux")

    editingActions.map(action => bindings(action).head.render) shouldBe List(
      "ctrl+f",
      "ctrl+h",
      "ctrl+g",
      "ctrl+shift+s"
    )
  }

  it should "supply Command defaults for core editing workflows on macOS" in {
    val bindings = HotkeyConfig.defaultBindingsFor("Mac OS X")

    editingActions.map(action => bindings(action).head.render) shouldBe List(
      "meta+f",
      "alt+meta+f",
      "meta+g",
      "meta+shift+s"
    )
  }

  it should "preserve a user override over its platform default" in {
    val config = HotkeyConfig.forOs("Mac OS X").withBinding(HotkeyAction.Find, "ctrl+alt+f")

    config.bindingsFor(HotkeyAction.Find).map(_.render) shouldBe List("ctrl+alt+f")
  }

  // Issue #1213: a real terminal cannot deliver Cmd/Meta as an ordinary keystroke the way AWT does for a focused
  // Swing window -- macOS's own Terminal.app/iTerm2 intercept Cmd+Q as their own "quit the terminal" shortcut before
  // it ever reaches a running program's stdin -- so TUI mode rewrites any hotkey still at its macOS default to the
  // Ctrl-based binding every terminal actually forwards, regardless of the host OS `HotkeyConfig.defaultBindings`
  // would otherwise pick.
  it should "rewrite an unmodified macOS default to its terminal-safe Ctrl binding" in {
    val config = HotkeyConfig.forOs("Mac OS X").forTerminalUse

    config.bindingsFor(HotkeyAction.Quit).map(_.render) shouldBe List("ctrl+q", "eof")
    config.bindingsFor(HotkeyAction.Save).map(_.render) shouldBe List("ctrl+s")
  }

  it should "leave a real user override of a macOS default untouched by the terminal-safe rewrite" in {
    val config = HotkeyConfig.forOs("Mac OS X").withBinding(HotkeyAction.Quit, "meta+shift+q").forTerminalUse

    config.bindingsFor(HotkeyAction.Quit).map(_.render) shouldBe List("meta+shift+q")
  }

  it should "leave already Ctrl-based (Linux/Windows) defaults unchanged by the terminal-safe rewrite" in {
    val config = HotkeyConfig.forOs("Linux").forTerminalUse

    config.bindings shouldBe HotkeyConfig.forOs("Linux").bindings
  }

  // Issue #2015: Cmd+Shift+Z is the macOS redo convention; Cmd+Y stays as a secondary because nothing else holds it.
  // Windows/Linux keep Ctrl+Y first and also accept Ctrl+Shift+Z, the other common editor redo key.
  it should "bind Redo to Cmd+Shift+Z on macOS, keeping Cmd+Y as a secondary" in {
    HotkeyConfig.defaultBindingsFor("Mac OS X")(HotkeyAction.Redo).map(_.render) shouldBe
      List("meta+shift+z", "meta+y")
  }

  it should "bind Redo to Ctrl+Y and Ctrl+Shift+Z on Windows and Linux" in
    List("Linux", "Windows 11").foreach { osName =>
      HotkeyConfig.defaultBindingsFor(osName)(HotkeyAction.Redo).map(_.render) shouldBe
        List("ctrl+y", "ctrl+shift+z")
    }

  it should "keep the default bindings conflict-free, command bindings included, on every OS" in
    List("Linux", "Windows 11", "Mac OS X").foreach { osName =>
      HotkeyConfig.validate(HotkeyConfig.forOs(osName)) shouldBe Right(())
      HotkeyConfig.forOs(osName).bindingsFor(HotkeyAction.Redo).size shouldBe 2
    }

  it should "rewrite the macOS Redo default to a working Ctrl binding for the terminal" in {
    val config = HotkeyConfig.forOs("Mac OS X").forTerminalUse

    config.bindingsFor(HotkeyAction.Redo).map(_.render) shouldBe List("ctrl+y", "ctrl+shift+z")
    HotkeyConfig.validate(config) shouldBe Right(())
  }

  it should "report conflicting bindings during validation" in {
    val bindings = Map(
      HotkeyAction.Find    -> HotkeyConfig.defaultBindingsFor("Linux")(HotkeyAction.Find),
      HotkeyAction.Replace -> HotkeyConfig.defaultBindingsFor("Linux")(HotkeyAction.Find)
    )

    HotkeyConfig.validate(bindings).isLeft shouldBe true
  }

  it should "unbind a conflicting trigger before assigning it to a new action" in {
    val config     = HotkeyConfig.forOs("Linux")
    val reassigned = config.withBindingUnbindingConflicts(HotkeyAction.Find, "ctrl+o")

    reassigned.bindingsFor(HotkeyAction.OpenFile).map(_.render) shouldBe Nil
    reassigned.bindingsFor(HotkeyAction.Find).map(_.render) shouldBe List("ctrl+o")
    HotkeyConfig.validate(reassigned.bindings) shouldBe Right(())
  }

  it should "unbind a conflicting focused keymap trigger before assigning it" in {
    val config =
      FocusedKeymapConfig().withBinding(KeymapGroup.CommandRunner)(CommandRunnerKeyAction.NavigateDown, "ctrl+enter")

    val reassigned = config.withBindingUnbindingConflicts(KeymapGroup.CommandRunner)(
      CommandRunnerKeyAction.Submit,
      "ctrl+enter"
    )

    reassigned.commandRunner.bindingsFor(CommandRunnerKeyAction.NavigateDown) shouldBe Nil
    reassigned.commandRunner.bindingsFor(CommandRunnerKeyAction.Submit).map(_.render) shouldBe List("ctrl+enter")
  }

  it should "preserve a valid keymap when resetting an override would conflict" in {
    val findDefault = HotkeyConfig.defaultBindings(HotkeyAction.Find).head
    val overridden = HotkeyConfig()
      .withBinding(HotkeyAction.Find, "ctrl+alt+f")
      .withBinding(HotkeyAction.Replace, findDefault)

    val reset = overridden.resetBinding(HotkeyAction.Find)

    reset shouldBe overridden
    HotkeyConfig.validate(reset.bindings) shouldBe Right(())
  }

  it should "parse and match a double modifier tap" in {
    val trigger = HotkeyTrigger.parse("ctrl+ctrl").getOrElse(fail("double modifier trigger"))

    trigger.render shouldBe "ctrl+ctrl"
    trigger.matches(KeyStrokeInfo(InputKey.Ctrl, None, Set.empty)) shouldBe true
    trigger.matches(KeyStrokeInfo(InputKey.Character, Some('c'), Set.empty)) shouldBe false
  }

  it should "include a platform primary modifier double tap for the command runner" in {
    HotkeyConfig.defaultBindingsFor("Linux")(HotkeyAction.ToggleCommandRunner).map(_.render) should contain("ctrl+ctrl")
    HotkeyConfig.defaultBindingsFor("Mac OS X")(HotkeyAction.ToggleCommandRunner).map(_.render) should contain(
      "meta+meta"
    )
  }

  it should "flag a bare-modifier double-tap trigger as a chord with no non-modifier key" in {
    HotkeyTrigger(InputKey.Ctrl, None, Set.empty).isBareModifierChord shouldBe true
    HotkeyTrigger(InputKey.Alt, None, Set.empty).isBareModifierChord shouldBe true
    HotkeyTrigger(InputKey.Shift, None, Set.empty).isBareModifierChord shouldBe true
    HotkeyTrigger(InputKey.Meta, None, Set.empty).isBareModifierChord shouldBe true
  }

  it should "not flag an ordinary combo binding as a bare-modifier chord" in {
    HotkeyTrigger(InputKey.Character, Some('f'), Set(Modifier.Ctrl)).isBareModifierChord shouldBe false
    HotkeyTrigger(InputKey.Enter, None, Set(Modifier.Ctrl)).isBareModifierChord shouldBe false
  }

  it should "preserve core editing overrides when configuration is saved and reloaded" in {
    val overrides = List(
      HotkeyAction.Find     -> "ctrl+alt+f",
      HotkeyAction.Replace  -> "ctrl+alt+h",
      HotkeyAction.GoToLine -> "ctrl+alt+g",
      HotkeyAction.SaveAs   -> "ctrl+alt+shift+s"
    )
    val config = overrides.foldLeft(AppConfig.default) {
      case (updated, (action, binding)) =>
        updated.withHotkeyOverride(action, binding)
    }
    val configFile = TestTemp.file("serenity-hotkeys", ".conf")

    ConfigManagerTestSupport.saveConfig(config, configFile) shouldBe true

    val reloaded = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    overrides.foreach {
      case (action, binding) =>
        reloaded.inputConfig.hotkeyConfig.bindingsFor(action).headOption.map(_.render) shouldBe Some(binding)
    }
  }

  it should "load a double modifier tap from the text configuration" in {
    val configFile = TestTemp.file("serenity-double-tap-hotkey", ".conf")
    Files.writeString(
      configFile,
      s"config.version = ${ConfigVersion.Current.value}\nhotkey.command_palette = ctrl+ctrl\n"
    )

    val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    config.inputConfig.hotkeyConfig.bindingsFor(HotkeyAction.ToggleCommandRunner).head.render shouldBe "ctrl+ctrl"
  }

  it should "round-trip all command palette bindings through config persistence" in {
    val config     = AppConfig.default.withHotkeyConfig(HotkeyConfig.forOs("Linux"))
    val configFile = TestTemp.file("serenity-multi-hotkey", ".conf")

    ConfigManagerTestSupport.saveConfig(config, configFile) shouldBe true

    val reloaded = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    reloaded.inputConfig.hotkeyConfig.bindingsFor(HotkeyAction.ToggleCommandRunner).map(_.render) shouldBe List(
      "ctrl+p",
      "ctrl+ctrl"
    )
  }

  it should "bind Toggle Shortcuts Help to plain F1 on every platform, unlike the primary-modifier-gated actions" in
    List("Linux", "Windows", "Mac OS X").foreach { osName =>
      val bindings = HotkeyConfig.defaultBindingsFor(osName)
      bindings(HotkeyAction.ToggleShortcutsHelp).map(_.render) shouldBe List("f1")
    }

  it should
    "bind tab reordering to Ctrl+Shift+PageUp/PageDown (Cmd+Shift on macOS), issue #1610's keyboard equivalent of drag-to-reorder" in
    List("Linux", "Windows", "Mac OS X").foreach { osName =>
      val bindings = HotkeyConfig.defaultBindingsFor(osName)
      val modifier = if osName == "Mac OS X" then "meta" else "ctrl"

      bindings(HotkeyAction.MoveTabLeft).map(_.render) shouldBe List(s"$modifier+shift+pageup")
      bindings(HotkeyAction.MoveTabRight).map(_.render) shouldBe List(s"$modifier+shift+pagedown")
    }

  it should "not collide MoveTabLeft/MoveTabRight with any other default binding" in {
    val bindings = HotkeyConfig.defaultBindingsFor("Linux")

    HotkeyConfig.validate(bindings) shouldBe Right(())
    val allTriggers  = bindings.valuesIterator.flatten.toList
    val moveTriggers = bindings(HotkeyAction.MoveTabLeft) ++ bindings(HotkeyAction.MoveTabRight)
    moveTriggers.foreach(trigger => allTriggers.count(_ == trigger) shouldBe 1)
  }

  it should "keep every default binding, including Toggle Shortcuts Help, conflict-free" in {
    HotkeyConfig.validate(HotkeyConfig.defaultBindingsFor("Linux")) shouldBe Right(())
    HotkeyConfig.defaultBindingsFor("Linux") should contain key HotkeyAction.ToggleShortcutsHelp
  }

  it should "bind pane splitting to Ctrl+Alt+V (horizontal) and Ctrl+Shift+D (vertical) on every platform" in
    List("Linux", "Windows", "Mac OS X").foreach { osName =>
      val bindings   = HotkeyConfig.defaultBindingsFor(osName)
      val modifier   = if osName == "Mac OS X" then "meta" else "ctrl"
      val horizontal = bindings(HotkeyAction.SplitPaneHorizontal).map(_.render)
      val vertical   = bindings(HotkeyAction.SplitPaneVertical).map(_.render)

      horizontal shouldBe List(if osName == "Mac OS X" then "alt+meta+v" else "ctrl+alt+v")
      vertical shouldBe List(s"$modifier+shift+d")
    }

  it should "bind pane closing to Ctrl+Shift+W (Cmd+Shift+W on macOS), the broader-scope variant of Close Tab" in
    List("Linux", "Windows", "Mac OS X").foreach { osName =>
      val bindings = HotkeyConfig.defaultBindingsFor(osName)
      val modifier = if osName == "Mac OS X" then "meta" else "ctrl"

      bindings(HotkeyAction.ClosePane).map(_.render) shouldBe List(s"$modifier+shift+w")
    }

  private val directionalFocusActions = List(
    HotkeyAction.FocusLeft,
    HotkeyAction.FocusRight,
    HotkeyAction.FocusUp,
    HotkeyAction.FocusDown
  )

  it should "bind directional focus to Alt+Arrow on Linux and Windows, without a conflict" in
    List("Linux", "Windows 11").foreach { os =>
      val bindings = HotkeyConfig.defaultBindingsFor(os)
      directionalFocusActions.map(action => bindings(action).map(_.render)) shouldBe
        List(List("alt+left"), List("alt+right"), List("alt+up"), List("alt+down"))
      HotkeyConfig.validate(bindings) shouldBe Right(())
    }

  it should "bind directional focus to Cmd+Option+Arrow on macOS, where Option+Arrow moves by word" in {
    val bindings = HotkeyConfig.defaultBindingsFor("Mac OS X")
    directionalFocusActions.map(action => bindings(action).map(_.render)) shouldBe
      List(List("alt+meta+left"), List("alt+meta+right"), List("alt+meta+up"), List("alt+meta+down"))
    HotkeyConfig.validate(bindings) shouldBe Right(())
  }

  it should "round-trip a rebound directional focus key" in {
    val configFile = TestTemp.file("serenity-focus-left", ".conf")
    Files.writeString(configFile, "hotkey.focus_left = ctrl+alt+h\n")

    val loaded = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))
    ConfigManagerTestSupport.saveConfig(loaded, configFile) shouldBe true
    val reloaded = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    reloaded.inputConfig.hotkeyConfig.bindingsFor(HotkeyAction.FocusLeft).map(_.render) shouldBe List("ctrl+alt+h")
    reloaded.inputConfig.hotkeyConfig.bindingsFor(HotkeyAction.FocusRight).map(_.render) shouldBe List("alt+right")
  }

  it should "round-trip the toggle_shortcuts_help config key" in {
    val configFile = TestTemp.file("serenity-toggle-shortcuts-help", ".conf")
    Files.writeString(configFile, "hotkey.toggle_shortcuts_help = ctrl+alt+k\n")

    val loaded = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    loaded.inputConfig.hotkeyConfig.bindingsFor(HotkeyAction.ToggleShortcutsHelp).map(_.render) shouldBe List(
      "ctrl+alt+k"
    )
  }

  it should "round-trip multi-bindings for every serialized hotkey action" in {
    val configFile = TestTemp.file("serenity-multi-hotkey-actions", ".conf")
    Files.writeString(
      configFile,
      """hotkey.file_search = ctrl+shift+f,alt+shift+f
        |hotkey.find = ctrl+alt+f,meta+alt+f
        |hotkey.replace = ctrl+alt+h,meta+alt+h
        |hotkey.go_to_line = ctrl+alt+g,meta+alt+g
        |hotkey.save_as = ctrl+alt+s,meta+alt+s
        |""".stripMargin
    )

    val loaded = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))
    ConfigManagerTestSupport.saveConfig(loaded, configFile) shouldBe true

    val reloaded = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    Map(
      HotkeyAction.FileSearch -> List("ctrl+shift+f", "alt+shift+f"),
      HotkeyAction.Find       -> List("ctrl+alt+f", "alt+meta+f"),
      HotkeyAction.Replace    -> List("ctrl+alt+h", "alt+meta+h"),
      HotkeyAction.GoToLine   -> List("ctrl+alt+g", "alt+meta+g"),
      HotkeyAction.SaveAs     -> List("ctrl+alt+s", "alt+meta+s")
    ).foreach {
      case (action, expected) =>
        reloaded.inputConfig.hotkeyConfig.bindingsFor(action).map(_.render) shouldBe expected
    }
  }
