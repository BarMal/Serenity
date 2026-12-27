package com.serenity.ui.theme.config

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import org.scalatest.EitherValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The bundled `dark` and `light` themes are the built-in palettes under their resource names, so the default theme
  * loads without parsing `themes/dark.conf`: the parse cost a launch 30-75 ms before its first frame (#2422). A theme
  * file of the same name in the user's themes folder still wins, as it always has.
  */
class BundledThemeLoadingSpec extends AnyFlatSpec with Matchers with EitherValues:

  /** Reads themes as the application does, from a user themes folder of the test's own, counting resource reads. */
  final private class CountingLoader(userThemes: Path) extends ThemeConfigLoader:
    val resourceReads = new AtomicInteger(0)

    override def getUserThemesDirectory: Path = userThemes

    override def loadThemeFromResource(resourcePath: String): IO[ThemeConfig] =
      IO(resourceReads.incrementAndGet()) >> super.loadThemeFromResource(resourcePath)

  private def emptyUserThemes: Path = TestTemp.directory("serenity-user-themes")

  private def parsedResource(name: String) =
    ThemeConfigLoader()
      .loadThemeFromResource(s"themes/$name.conf")
      .map(ConfigurableThemeManager.configToTheme(_).value)
      .unsafeRunSync()

  List("dark", "light").foreach { name =>
    s"The bundled $name theme" should "load without reading its theme file" in {
      val loader = CountingLoader(emptyUserThemes)

      ConfigurableThemeManager(loader).loadThemeByName(name).unsafeRunSync()

      loader.resourceReads.get shouldBe 0
    }

    it should s"be the theme themes/$name.conf describes, field for field" in {
      val loaded = ConfigurableThemeManager(CountingLoader(emptyUserThemes)).loadThemeByName(name).unsafeRunSync()
      loaded shouldBe parsedResource(name)
    }
  }

  "A dark.conf in the user's themes folder" should "still be the dark theme that loads" in {
    val userThemes = emptyUserThemes
    val ownColours = Files
      .readString(Path.of("src/main/resources/themes/dark.conf"))
      .replaceFirst("background = \"#0B0F14\"", "background = \"#123456\"")
    Files.writeString(userThemes.resolve("dark.conf"), ownColours)

    val loaded = ConfigurableThemeManager(CountingLoader(userThemes)).loadThemeByName("dark").unsafeRunSync()

    loaded should not be parsedResource("dark")
    loaded.name shouldBe "dark"
  }

  "A bundled theme with no built-in palette" should "still be read from its theme file" in {
    val loader = CountingLoader(emptyUserThemes)

    val loaded = ConfigurableThemeManager(loader).loadThemeByName("high-contrast").unsafeRunSync()

    loader.resourceReads.get shouldBe 1
    loaded shouldBe parsedResource("high-contrast")
  }
