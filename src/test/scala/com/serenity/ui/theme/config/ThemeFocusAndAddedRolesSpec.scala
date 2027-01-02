package com.serenity.ui.theme.config

import cats.effect.unsafe.implicits.global
import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.{Theme, ThemeColor}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A theme can name a colour for what has focus, and a pair for text that was added. */
class ThemeFocusAndAddedRolesSpec extends AnyFlatSpec with Matchers:

  private val amber     = RenderColor.fromArgb(0xffc79a4b)
  private val leaf      = UiTokenConfig("#8CCB9E", "#18291C")
  private val leafToken = ThemeColor(RenderColor.fromArgb(0xff8ccb9e), RenderColor.fromArgb(0xff18291c))

  private val unnamed = ThemeConfig.defaultDark.copy(ui = ThemeConfig.defaultDark.ui.copy(focus = None, added = None))

  private def withFocus(focus: String): ThemeConfig        = unnamed.copy(ui = unnamed.ui.copy(focus = Some(focus)))
  private def withAdded(added: UiTokenConfig): ThemeConfig = unnamed.copy(ui = unnamed.ui.copy(added = Some(added)))

  private def themeOf(config: ThemeConfig): Theme =
    ConfigurableThemeManager.configToTheme(config).fold(fail(_), identity)

  private def reread(config: ThemeConfig): ThemeConfig =
    ThemeConfigLoader().loadThemeFromString(ThemeConfigWriter.render(config)).unsafeRunSync()

  "A theme that names no focus colour" should "use its border" in {
    themeOf(unnamed).focus shouldBe themeOf(unnamed).border
  }

  "A theme that names a focus colour" should "leave its border as it was" in {
    val theme = themeOf(withFocus("#C79A4B"))

    theme.focus shouldBe amber
    theme.border shouldBe themeOf(unnamed).border
  }

  it should "be refused when it is no colour" in {
    ConfigurableThemeManager.configToTheme(withFocus("amber-ish")).isLeft shouldBe true
  }

  "A theme that names no added pair" should "use one made for the brightness of its page" in {
    themeOf(unnamed).added shouldBe Theme.AddedOnDark
    val lightPage = ThemeConfig.defaultLight.copy(ui = ThemeConfig.defaultLight.ui.copy(added = None))
    themeOf(lightPage).added shouldBe Theme.AddedOnLight
  }

  "A theme that names an added pair" should "use it" in {
    themeOf(withAdded(leaf)).added shouldBe leafToken
  }

  it should "be refused when either colour is none" in {
    ConfigurableThemeManager.configToTheme(withAdded(leaf.copy(background = "leafy"))).isLeft shouldBe true
  }

  "A saved theme" should "carry the two roles only when the theme names them" in {
    reread(withFocus("#C79A4B")).ui.focus shouldBe Some("#C79A4B")
    reread(withAdded(leaf)).ui.added shouldBe Some(leaf)

    val saved = ThemeConfigWriter.themeToConfig(themeOf(unnamed))
    saved.ui.focus shouldBe None
    saved.ui.added shouldBe None
    reread(saved).ui.focus shouldBe None
    reread(saved).ui.added shouldBe None
  }

  it should "give the same roles back once reread" in {
    val named = withFocus("#C79A4B")
    val theme = themeOf(named.copy(ui = named.ui.copy(added = Some(leaf))))
    val again = themeOf(reread(ThemeConfigWriter.themeToConfig(theme)))

    again.focus shouldBe amber
    again.added shouldBe leafToken
  }

  "The theme creator" should "show the roles in use and set ones of the theme's own" in {
    val creator = ThemeCreatorState.fromTheme(themeOf(unnamed))
    val shown   = creator.rows.map(row => row.path -> row.value).toMap

    shown("ui.focus") shouldBe unnamed.ui.border
    creator.selectPath("ui.focus").replaceSelectedValue("#C79A4B").draftConfig.ui.focus shouldBe Some("#C79A4B")

    val greened = creator
      .selectPath("ui.added.foreground")
      .replaceSelectedValue("#8CCB9E")
      .selectPath("ui.added.background")
      .replaceSelectedValue("#18291C")
    greened.draftConfig.ui.added shouldBe Some(leaf)
    shown("ui.added.foreground") shouldBe "#7FD1A0"
  }

  private val loader = ThemeConfigLoader()

  loader.listBundledThemes.unsafeRunSync().foreach { name =>
    lazy val theme = ConfigurableThemeManager(loader).loadThemeByName(name).unsafeRunSync()

    s"The bundled $name theme" should "show focus at 3:1 on its page and its panels, and never in a selection's colour" in {
      Theme.contrastRatio(theme.focus, theme.background) should be >= 3.0
      Theme.contrastRatio(theme.focus, theme.panel.background) should be >= 3.0
      theme.focus should not be theme.selection.background
      theme.focus should not be theme.textSelection.background
    }

    it should "set added text at 4.5:1 on its own ground and on the page" in {
      Theme.contrastRatio(theme.added.foreground, theme.added.background) should be >= 4.5
      Theme.contrastRatio(theme.foreground, theme.added.background) should be >= 4.5
      Theme.contrastRatio(theme.added.foreground, theme.background) should be >= 4.5
    }
  }
