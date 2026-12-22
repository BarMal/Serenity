package com.serenity.config

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.ui.fonts.FontLoader.{FontConfig, TextScaleMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Automatic text scale follows the screen, so the scale one screen had must neither reach the config file nor turn the
  * mode into a fixed one the next time the file is read.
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

  private def onScreen(config: AppConfig, scale: Double): AppConfig =
    config.withFontConfig(config.editorConfig.fontConfig.resolveAutoTextScale(scale))

  /** A launch on a screen of `scale` that changes one unrelated setting and saves. */
  private def saveSomethingElse(file: Path, scale: Double): Unit =
    val running = onScreen(loadedFrom(file), scale)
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

    it should "stay automatic after a save on a 2x screen, and draw 12 pt text at 12 pt on a 1x one" in {
      val file = configFile(Some(s"$spelling = auto\n"))
      saveSomethingElse(file, scale = 2.0)

      fontsLoadedFrom(file).textScaleMode shouldBe TextScaleMode.Auto
      onScreen(loadedFrom(file), 1.0).editorConfig.fontConfig.scaledUiFontSize shouldBe 12.0f
      onScreen(loadedFrom(file), 2.0).editorConfig.fontConfig.scaledUiFontSize shouldBe 24.0f
    }

    it should "be taken at its word when it says off" in {
      val file = configFile(Some(s"$spelling = off\ntypography.scale.factor = 2.0\n"))
      fontsLoadedFrom(file).textScaleMode shouldBe TextScaleMode.Off
      fontsLoadedFrom(file).textScaleMultiplier shouldBe 1.0
    }
  }

  List(None -> "no file", Some("editor.word_wrap = true\n") -> "a file that says nothing of the scale").foreach {
    case (content, name) =>
      s"A first save on a 2x screen with $name" should "leave the scale automatic" in {
        val file = configFile(content)
        saveSomethingElse(file, scale = 2.0)

        fontsLoadedFrom(file).textScaleMode shouldBe TextScaleMode.Auto
        onScreen(loadedFrom(file), 1.0).editorConfig.fontConfig.scaledUiFontSize shouldBe 12.0f
      }
  }

  "The scale of the screen" should "not be written while the mode is automatic" in {
    val at = (scale: Double) => ConfigManager.configToString(onScreen(AppConfig.default, scale))
    at(2.0) shouldBe at(1.0)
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
