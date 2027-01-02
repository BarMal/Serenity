package com.serenity.ui.theme.config

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.ui.theme.{DefaultThemes, ThemeTone}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Whether a theme is light or dark, as the theme picker sorts it: told without reading the bundled theme files. */
class ThemeToneSpec extends AnyFlatSpec with Matchers:

  final private class ReadCountingLoader(userThemes: Path) extends ThemeConfigLoader:
    val resourcesRead                         = java.util.concurrent.atomic.AtomicInteger(0)
    override def getUserThemesDirectory: Path = userThemes

    override def loadThemeFromResource(resourcePath: String) =
      resourcesRead.incrementAndGet(): Unit
      super.loadThemeFromResource(resourcePath)

  private def userThemes(files: (String, String)*): Path =
    val folder = TestTemp.directory("serenity-theme-tones")
    files.foreach((name, text) => Files.writeString(folder.resolve(s"$name.conf"), text))
    folder

  private def named(config: ThemeConfig, name: String): String = ThemeConfigWriter.render(config.copy(name = name))

  private def toneOf(name: String, loader: ThemeConfigLoader): Option[ThemeTone] =
    ConfigurableThemeManager(loader).toneOf(name).unsafeRunSync()

  ThemeConfigLoader().listBundledThemes.unsafeRunSync().foreach { name =>
    s"The bundled $name theme" should "be listed by what its page is, without its file being read" in {
      val loader = ReadCountingLoader(userThemes())
      val page   = ConfigurableThemeManager(ThemeConfigLoader()).loadThemeFromResource(s"themes/$name.conf")

      toneOf(name, loader) shouldBe Some(page.unsafeRunSync().tone)
      loader.resourcesRead.get shouldBe 0
    }
  }

  "The built-in themes" should "be listed by what their pages are" in
    DefaultThemes.allInternal.foreach { (name, theme) =>
      toneOf(name, ReadCountingLoader(userThemes())) shouldBe Some(theme.tone)
    }

  "A theme of the user's own" should "be judged by its page, whatever its name says" in {
    val folder = userThemes(
      "midnight-dark" -> named(ThemeConfig.defaultLight, "midnight-dark"),
      "light"         -> named(ThemeConfig.defaultDark, "light")
    )

    toneOf("midnight-dark", ReadCountingLoader(folder)) shouldBe Some(ThemeTone.Light)
    toneOf("light", ReadCountingLoader(folder)) shouldBe Some(ThemeTone.Dark)
  }

  it should "have no tone when its file cannot be read, unless a bundled theme stands in for it" in {
    val folder = userThemes("mine" -> "theme { nonsense", "light" -> "theme { nonsense")

    toneOf("mine", ReadCountingLoader(folder)) shouldBe None
    toneOf("light", ReadCountingLoader(folder)) shouldBe Some(ThemeTone.Light)
  }
