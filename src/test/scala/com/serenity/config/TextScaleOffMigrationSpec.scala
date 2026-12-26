package com.serenity.config

import java.nio.file.Files

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.rope.Balance
import com.serenity.session.given
import com.serenity.session.SessionState
import com.serenity.state.models.AppState
import com.serenity.ui.fonts.FontLoader.TextScaleMode
import io.circe.syntax.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Automatic text and text scale "off" came to draw alike once the screen's scale was applied only by the renderer
  * (#2965), so "off" is no longer a choice of its own (#2389). A file or session that says off is read as automatic.
  */
class TextScaleOffMigrationSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val configBefore = ConfigVersion(4)

  private val modeSpellings = List("typography.scale.mode", "font.scale.mode", "font_scale_mode")
  private val offSpellings  = List("off", "none", "disabled", "OFF")

  private def fileWith(version: ConfigVersion, lines: String*): java.nio.file.Path =
    val file = TestTemp.file("serenity-text-scale-off", ".conf")
    Files.writeString(file, (s"config.version = ${version.value}" +: lines).mkString("\n"))
    file

  private def load(file: java.nio.file.Path): ConfigLoadResult =
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString), ConfigManagerTestSupport.linuxPlan)

  for
    spelling <- modeSpellings
    off      <- offSpellings
  do
    s"A config file written before Off was merged into Auto, saying $spelling = $off" should
      "load with automatic text, and say why" in {
        val result = load(fileWith(configBefore, s"$spelling = $off", "typography.scale.factor = 2.0"))

        result.config.editorConfig.fontConfig.textScaleMode shouldBe TextScaleMode.Auto
        result.config.editorConfig.fontConfig.textScaleMultiplier shouldBe 1.0
        result.report.migrationNotes.map(_.message).mkString should include("auto")
      }

  "A config file written before Off was merged into Auto" should "be saved back saying auto" in {
    val file   = fileWith(configBefore, "typography.scale.mode = off")
    val loaded = load(file).config
    ConfigManager.saveConfigIO(loaded, file).unsafeRunSync() shouldBe Right(())

    val saved = Files.readString(file)
    saved should include("typography.scale.mode = auto")
    saved should not include "typography.scale.mode = off"
  }

  it should "keep a manual scale as it was, and say nothing of it" in {
    val result = load(fileWith(configBefore, "typography.scale.mode = manual", "typography.scale.factor = 1.5"))

    result.config.editorConfig.fontConfig.textScaleMode shouldBe TextScaleMode.Manual
    result.config.editorConfig.fontConfig.textScaleMultiplier shouldBe 1.5
    result.report.migrationNotes shouldBe Nil
  }

  "A config file written since, that still says off" should "load with automatic text rather than be refused" in {
    val result = load(fileWith(ConfigVersion.Current, "typography.scale.mode = off"))

    result.config.editorConfig.fontConfig.textScaleMode shouldBe TextScaleMode.Auto
    result.report.invalidEntries shouldBe Nil
  }

  private def sessionSaying(mode: String): String =
    val json = SessionState.fromAppState(AppState.initial(AppConfig.default)).asJson.noSpaces
    json should include("\"textScaleMode\":\"auto\"")
    json.replace("\"textScaleMode\":\"auto\"", s"\"textScaleMode\":\"$mode\"")

  offSpellings.foreach { off =>
    s"A session saved with text scale $off" should "restore with automatic text" in {
      io.circe.parser
        .decode[SessionState](sessionSaying(off))
        .map(_.config.editorConfig.fontConfig.textScaleMode) shouldBe Right(TextScaleMode.Auto)
    }
  }
