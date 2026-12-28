package com.serenity.ui.theme.config

import java.nio.file.Files

import cats.effect.unsafe.implicits.global
import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A theme can name an accent of its own; one that does not keeps its caret's colour as the accent. */
class ThemeAccentRoleSpec extends AnyFlatSpec with Matchers:

  private val rust = RenderColor.fromArgb(0xffcc5522)

  private def themeOf(config: ThemeConfig): Theme =
    ConfigurableThemeManager.configToTheme(config).fold(fail(_), identity)

  private def withAccent(accent: Option[String]): ThemeConfig =
    ThemeConfig.defaultDark.copy(ui = ThemeConfig.defaultDark.ui.copy(accent = accent))

  private def reread(config: ThemeConfig): ThemeConfig =
    val file = Files.createTempFile("accent-theme", ".conf")
    try
      ThemeConfigWriter.write(config, file).unsafeRunSync()
      ThemeConfigLoader().loadThemeFromFile(file).unsafeRunSync()
    finally
      val _ = Files.deleteIfExists(file)

  "A theme that names no accent" should "use its caret's colour" in {
    val theme = themeOf(withAccent(None))

    theme.accent shouldBe theme.cursor
    theme.copy(cursor = rust).accent shouldBe rust
  }

  "A theme that names an accent" should "leave its caret as it was" in {
    val theme = themeOf(withAccent(Some("#CC5522")))

    theme.accent shouldBe rust
    theme.cursor shouldBe Theme.dark.cursor
  }

  it should "be refused when the accent is no colour" in {
    ConfigurableThemeManager.configToTheme(withAccent(Some("rust-ish"))).isLeft shouldBe true
  }

  "A saved theme" should "carry an accent only when the theme names one" in {
    reread(withAccent(Some("#CC5522"))).ui.accent shouldBe Some("#CC5522")
    reread(withAccent(None)).ui.accent shouldBe None
    ThemeConfigWriter.themeToConfig(themeOf(withAccent(None))).ui.accent shouldBe None
    themeOf(ThemeConfigWriter.themeToConfig(themeOf(withAccent(Some("#CC5522"))))).accent shouldBe rust
  }
