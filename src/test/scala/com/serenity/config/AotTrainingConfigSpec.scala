package com.serenity.config

import java.nio.file.{Files, Paths}

import com.serenity.ui.fonts.FontLoader
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The config file AOT training starts from (scripts/aot-training-config.conf). A returning user's launch reads one, so
  * training must too, or the parse, migration and settle paths are left out of the cache. These pin that the file still
  * reaches each of those paths, rather than drifting into a file the loader skims past.
  */
class AotTrainingConfigSpec extends AnyFlatSpec with Matchers:

  private val fixture = Paths.get("scripts", "aot-training-config.conf")

  private def loaded = ConfigManager.parseConfigResult(fixture)

  "The AOT training config" should "be a whole file as the app writes one, not a handful of keys" in {
    Files.readAllLines(fixture).stream().filter(_.contains(" = ")).count() should be >= 150L
  }

  it should "be upgraded by a migration step on load" in {
    loaded.report.migratedFrom shouldBe Some(ConfigVersion(3))
    loaded.config.editorConfig.fontConfig.textFontFamily shouldBe FontLoader.BundledProseFontFamily
  }

  it should "change a hotkey and the summon modifiers, so settling bindings does real work" in {
    val written = ConfigFileFormat.render(loaded.config)
    written should include("""hotkey.save = ["ctrl+shift+f12"]""")
    written should include("ui.summon.modifiers = \"ctrl+alt\"")
  }

  it should "leave every other setting at its default, so training draws what a launch without a config file draws" in {
    val loadedLines  = ConfigFileFormat.render(loaded.config).linesIterator.toSet
    val defaultLines = ConfigFileFormat.render(AppConfig.default).linesIterator.toSet
    (loadedLines diff defaultLines) shouldBe Set(
      """hotkey.save = ["ctrl+shift+f12"]""",
      "ui.summon.modifiers = \"ctrl+alt\""
    )
  }

  it should "hold only settings the loader accepts" in {
    val report = loaded.report
    (
      report.unknownKeys,
      report.invalidEntries,
      report.removedKeys,
      report.deprecatedEntries,
      report.hotkeyConflicts
    ) shouldBe
      (Nil, Nil, Nil, Nil, Nil)
  }
