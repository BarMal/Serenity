package com.serenity.config

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.ui.fonts.FontLoader.{FontConfig, TextScaleMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Automatic text scale is the screen's, which the renderer applies (#2389), so no screen's scale may reach the config
  * file or turn the mode into a fixed one the next time the file is read.
  */
class AutoTextScaleRoundTripSpec extends AnyFlatSpec with Matchers:

  private val modeSpellings: List[String] =
    ConfigRegistry.find("typography.scale.mode").fold(Nil)(_.spellings.toList.sorted)

  private def configFile(content: Option[String]): Path =
    val file = TestTemp.directory("auto-text-scale").resolve("config.conf")
    content.foreach(Files.writeString(file, _))
    file

  private def fontsLoadedFrom(file: Path): FontConfig = loadedFrom(file).editorConfig.fontConfig

  private def loadedFrom(file: Path): AppConfig =
    ConfigManager
      .loadConfigResultIO(Some(file.toString))
      .unsafeRunSync()
      .fold(error => fail(error.message), _.config)

  private def resolved(config: AppConfig): AppConfig =
    config.withFontConfig(config.editorConfig.fontConfig.resolvedTextScale)

  /** A launch that changes one unrelated setting and saves. */
  private def saveSomethingElse(file: Path): Unit =
    val running = resolved(loadedFrom(file))
    val changed = running.withSurfaceConfig(
      running.surfaceConfig.copy(showLineNumbers = !running.surfaceConfig.showLineNumbers)
    )
    ConfigManager.saveConfigIO(changed, file).unsafeRunSync() shouldBe Right(())

  "The text scale mode" should "have the spellings this spec goes through" in {
    modeSpellings should contain allOf ("typography.scale.mode", "font.scale.mode", "font_scale_mode")
  }

  modeSpellings.foreach { spelling =>
    s"A file that says $spelling = auto" should "stay automatic though it also carries a factor" in {
      val file = configFile(Some(s"$spelling = auto\ntypography.scale.factor = 2.0\n"))
      fontsLoadedFrom(file).textScaleMode shouldBe TextScaleMode.Auto
    }

    it should "stay automatic after a save, and draw 12 pt text at 12 pt" in {
      val file = configFile(Some(s"$spelling = auto\ntypography.scale.factor = 2.0\n"))
      saveSomethingElse(file)

      fontsLoadedFrom(file).textScaleMode shouldBe TextScaleMode.Auto
      resolved(loadedFrom(file)).editorConfig.fontConfig.scaledUiFontSize shouldBe 12.0f
    }

    it should "read off as automatic, the two drawing alike" in {
      val file = configFile(Some(s"$spelling = off\ntypography.scale.factor = 2.0\n"))
      fontsLoadedFrom(file).textScaleMode shouldBe TextScaleMode.Auto
      fontsLoadedFrom(file).textScaleMultiplier shouldBe 1.0
    }
  }

  List(None -> "no file", Some("editor.word_wrap = true\n") -> "a file that says nothing of the scale").foreach {
    case (content, name) =>
      s"A first save with $name" should "leave the scale automatic" in {
        val file = configFile(content)
        saveSomethingElse(file)

        fontsLoadedFrom(file).textScaleMode shouldBe TextScaleMode.Auto
        resolved(loadedFrom(file)).editorConfig.fontConfig.scaledUiFontSize shouldBe 12.0f
      }
  }

  "A screen's scale an earlier build kept in the multiplier" should "not be written while the mode is automatic" in {
    val savedOnA2xScreen = AppConfig.default.withFontConfig(
      AppConfig.default.editorConfig.fontConfig.copy(textScaleMode = TextScaleMode.Auto, textScaleMultiplier = 2.0)
    )
    ConfigManager.configToString(resolved(savedOnA2xScreen)) shouldBe
      ConfigManager.configToString(resolved(AppConfig.default))
  }

  "A scale the user chose" should "be written and read back as it is" in {
    val chosen = AppConfig.default.withFontConfig(
      AppConfig.default.editorConfig.fontConfig.copy(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 2.0)
    )
    val file = configFile(Some(ConfigManager.configToString(chosen)))
    val font = fontsLoadedFrom(file)
    (font.textScaleMode, font.textScaleMultiplier) shouldBe (TextScaleMode.Manual, 2.0)
  }

  it should "be manual when the file gives a factor and no mode, as files did before there was a mode" in {
    val font = fontsLoadedFrom(configFile(Some("font.text_scale = 1.5\n")))
    (font.textScaleMode, font.textScaleMultiplier) shouldBe (TextScaleMode.Manual, 1.5)
  }
