package com.serenity

import java.nio.file.Files

import com.serenity.config.*
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Window size/chrome, interface density, and general UI metrics (element gap, corner radius, outline thickness). */
class ConfigManagerWindowInterfaceConfigSpec extends AnyFlatSpec with Matchers with OptionValues:

  "ConfigManager" should "load and write preferred window size" in {
    val configFile = TestTemp.file("serenity-window-size-config", ".conf")
    Files.writeString(
      configFile,
      """window.preferred.width = 1400
        |window.preferred.height = 900
        |""".stripMargin
    )

    val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    config.preferredWindowSize shouldBe Some(PreferredWindowSize(1400, 900))
    ConfigManager.configToString(config) should include("window.preferred.width = 1400")
    ConfigManager.configToString(config) should include("window.preferred.height = 900")
  }

  it should "load and write window chrome mode" in {
    val configFile = TestTemp.file("serenity-window-chrome-config", ".conf")
    Files.writeString(
      configFile,
      """window.chrome = auto
        |""".stripMargin
    )

    val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    config.windowChromeMode shouldBe WindowChromeMode.Auto
    ConfigManager.configToString(config) should include(
      "# Window chrome: auto uses themed chrome on Linux; native preserves OS snap and window animations; native-themed uses\n" +
        "# Windows system chrome colours; custom is themed and applies after restart\n" +
        "window.chrome = auto"
    )
  }

  it should "report invalid window config values through the window schema" in {
    val configFile = TestTemp.file("serenity-window-invalid-config", ".conf")
    Files.writeString(
      configFile,
      """window.chrome = themed-ish
        |window.preferred.width = very-wide
        |""".stripMargin
    )

    val result = ConfigManagerTestSupport.loadConfigResult(Some(configFile.toString))

    result.report.invalidEntries.map(_.key) should contain("window.chrome")
    result.report.invalidEntries.map(_.key) should contain("window.preferred.width")
  }

  it should "load and write interface density mode" in {
    val configFile = TestTemp.file("serenity-density-config", ".conf")
    Files.writeString(
      configFile,
      """ui.density = spacious
        |""".stripMargin
    )

    val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    config.interfaceDensity shouldBe InterfaceDensity.Spacious
    ConfigManager.configToString(config) should include("ui.density = spacious")
  }

  it should "default the file dialog to auto, and load and write each mode" in {
    AppConfig.conventional.fileDialogMode shouldBe FileDialogMode.Auto

    List("auto" -> FileDialogMode.Auto, "native" -> FileDialogMode.Native, "swing" -> FileDialogMode.Swing).foreach {
      (text, expected) =>
        val configFile = TestTemp.file("serenity-file-dialog-config", ".conf")
        Files.writeString(configFile, s"ui.file_dialog = $text\n")

        val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

        config.fileDialogMode shouldBe expected
        ConfigManager.configToString(config) should include(s"ui.file_dialog = $text")
    }
  }

  it should "default the menu bar's underlined letters to on-alt, and load and write each choice" in {
    AppConfig.conventional.menuLetterUnderline shouldBe MenuLetterUnderline.OnAlt

    List("on-alt" -> MenuLetterUnderline.OnAlt, "always" -> MenuLetterUnderline.Always).foreach { (text, expected) =>
      val configFile = TestTemp.file("serenity-menu-letters-config", ".conf")
      Files.writeString(configFile, s"ui.menu_bar.underline_letters = $text\n")

      val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

      config.menuLetterUnderline shouldBe expected
      ConfigManager.configToString(config) should include(s"ui.menu_bar.underline_letters = $text")
    }
  }

  it should "report an unknown underlined-letters choice as an invalid entry and keep the default" in {
    val configFile = TestTemp.file("serenity-menu-letters-invalid-config", ".conf")
    Files.writeString(configFile, "ui.menu_bar.underline_letters = never\n")

    val result = ConfigManagerTestSupport.loadConfigResult(Some(configFile.toString))

    result.report.invalidEntries.map(_.key) should contain("ui.menu_bar.underline_letters")
    result.config.menuLetterUnderline shouldBe MenuLetterUnderline.OnAlt
  }

  it should "report an unknown file dialog mode as an invalid entry and keep the default" in {
    val configFile = TestTemp.file("serenity-file-dialog-invalid-config", ".conf")
    Files.writeString(configFile, "ui.file_dialog = gtk\n")

    val result = ConfigManagerTestSupport.loadConfigResult(Some(configFile.toString))

    result.report.invalidEntries.map(_.key) should contain("ui.file_dialog")
    result.config.fileDialogMode shouldBe FileDialogMode.Auto
  }

  it should "report invalid interface config values through the interface schema" in {
    val configFile = TestTemp.file("serenity-interface-invalid-config", ".conf")
    Files.writeString(
      configFile,
      """ui.density = roomy
        |ui.element_gap = wide
        |ui.outline_thickness =
        |""".stripMargin
    )

    val result = ConfigManagerTestSupport.loadConfigResult(Some(configFile.toString))

    result.report.invalidEntries.map(_.key) should contain("ui.density")
    result.report.invalidEntries.map(_.key) should contain("ui.element_gap")
    result.report.invalidEntries.map(_.key) should contain("ui.outline_thickness")
  }

  it should "load and write UI element gaps" in {
    val configFile = TestTemp.file("serenity-ui-gap-config", ".conf")
    Files.writeString(
      configFile,
      """ui.element_gap = 3
        |""".stripMargin
    )

    val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    config.uiElementGap shouldBe Some(3)
    ConfigManager.configToString(config) should include("ui.element_gap = 3")
  }

  it should "load and write UI outline thickness" in {
    val configFile = TestTemp.file("serenity-ui-outline-thickness-config", ".conf")
    Files.writeString(
      configFile,
      """ui.outline_thickness = 4
        |""".stripMargin
    )

    val config = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))

    config.uiOutlineThicknessPx shouldBe 4
    ConfigManager.configToString(config) should include("ui.outline_thickness = 4")
  }

  it should "store interface density and chrome metrics inside the interface sub-config" in {
    val config = AppConfig.conventional
      .withInterfaceDensity(InterfaceDensity.Spacious)
      .withUiElementGap(Some(3))
      .withUiOutlineThicknessPx(4)

    config.interfaceConfig shouldBe InterfaceConfig(
      density = InterfaceDensity.Spacious,
      elementGap = Some(3),
      outlineThicknessPx = 4
    )
  }
