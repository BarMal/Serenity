package com.serenity.config

import java.nio.file.Files

import com.serenity.TestTemp
import com.serenity.rope.Balance
import com.serenity.session.given
import com.serenity.session.{SchemaVersion, SessionState}
import com.serenity.state.models.AppState
import com.serenity.ui.fonts.{FontLoader, LogicalFontFamilies}
import io.circe.syntax.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The prose and UI default moved from the logical `SansSerif` to the bundled Noto Sans (#2788). Config files and
  * sessions written before then spell the old default out, so they move to the new one once, when read; one written
  * since then keeps `SansSerif` as a choice.
  */
class BundledProseFontMigrationSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bundled = FontLoader.BundledProseFontFamily

  private val configBefore  = ConfigVersion(3)
  private val sessionBefore = SchemaVersion(6)

  private def load(version: ConfigVersion, lines: String*): ConfigLoadResult =
    val file = TestTemp.file("serenity-prose-font", ".conf")
    Files.writeString(file, (s"config.version = ${version.value}" +: lines).mkString("\n"))
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString), ConfigManagerTestSupport.linuxPlan)

  private def families(config: AppConfig): (String, String) =
    (config.editorConfig.fontConfig.textFontFamily, config.editorConfig.fontConfig.uiFontFamily)

  "A config file written before the bundled default" should "move a prose or UI SansSerif to Noto Sans" in {
    val result = load(configBefore, "typography.prose.family = SansSerif", "typography.ui.family = sansserif")

    families(result.config) shouldBe (bundled, bundled)
    result.report.migrationNotes.map(_.message).mkString should include(bundled)
  }

  it should "move the old spellings of those settings too" in {
    families(load(configBefore, "font.text.family = SansSerif", "font_ui_family = SANSSERIF").config) shouldBe
      (bundled, bundled)
  }

  it should "keep any other family" in {
    families(load(configBefore, "typography.prose.family = Serif", "typography.ui.family = Inter").config) shouldBe
      ("Serif", "Inter")
  }

  "A config file written since" should "keep SansSerif as a choice" in {
    val result = load(ConfigVersion.Current, "typography.prose.family = SansSerif", "typography.ui.family = SansSerif")

    families(result.config) shouldBe (LogicalFontFamilies.SansSerif, LogicalFontFamilies.SansSerif)
    result.report.migrationNotes shouldBe Nil
  }

  private def session(version: SchemaVersion, prose: String, ui: String): String =
    val config = AppConfig.default.withFontConfig(
      AppConfig.default.editorConfig.fontConfig.copy(textFontFamily = prose, uiFontFamily = ui)
    )
    SessionState
      .fromAppState(AppState.initial(config))
      .asJson
      .mapObject(_.add("schemaVersion", version.value.asJson))
      .noSpaces

  private def restored(json: String): (String, String) =
    io.circe.parser
      .decode[SessionState](json)
      .map(state => families(state.config))
      .getOrElse(fail("the session does not decode"))

  "A session saved before the bundled default" should "move a prose or UI SansSerif to Noto Sans" in {
    restored(session(sessionBefore, "SansSerif", "sansserif")) shouldBe (bundled, bundled)
  }

  it should "keep any other family" in {
    restored(session(sessionBefore, "Serif", "Inter")) shouldBe ("Serif", "Inter")
  }

  "A session saved since" should "keep SansSerif as a choice" in {
    restored(session(SessionState.CurrentSchemaVersion, "SansSerif", "SansSerif")) shouldBe
      (LogicalFontFamilies.SansSerif, LogicalFontFamilies.SansSerif)
  }
