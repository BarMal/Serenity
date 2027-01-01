package com.serenity.ui.theme.config

import cats.effect.unsafe.implicits.global
import com.serenity.ui.theme.{SyntaxElement, Theme, ThemeContrastSpec}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The three looks of the design canvas as bundled themes. */
class CanvasThemesSpec extends AnyFlatSpec with Matchers:

  private val loader = ThemeConfigLoader()
  private val names  = List("paper-light", "harbour-dark", "graphite-dark")

  private def bundled(name: String): Theme =
    ConfigurableThemeManager(loader).loadThemeByName(name).unsafeRunSync()

  names.foreach { name =>
    s"The $name theme" should "be offered, and load under its own name" in {
      loader.listBundledThemes.unsafeRunSync() should contain(name)
      bundled(name).name shouldBe name
    }

    it should "set all its text at 4.5:1 or better, on every ground it is drawn on" in {
      val theme    = bundled(name)
      val inherent = ThemeContrastSpec.pairsOf(theme).filter(_.kind == ThemeContrastSpec.PairKind.Text)
      val more = List(
        "selected text"         -> Theme.contrastRatio(theme.textSelection.foreground, theme.textSelection.background),
        "muted on panel"        -> Theme.contrastRatio(theme.muted, theme.panel.background),
        "muted on selected row" -> Theme.contrastRatio(theme.muted, theme.selection.background)
      )
      val low = inherent.filter(_.ratio < 4.5).map(_.describe) ++ more.filter(_._2 < 4.5).map((role, r) => s"$role $r")

      withClue(low.mkString("\n", "\n", "\n"))(low shouldBe empty)
    }

    it should "keep its caret at 3:1 on the page and on selected text" in {
      val theme = bundled(name)
      Theme.contrastRatio(theme.cursor, theme.background) should be >= 3.0
      Theme.contrastRatio(theme.cursor, theme.textSelection.background) should be >= 3.0
    }

    it should "mark the active pane with a line at 3:1 on the page" in {
      val theme = bundled(name)
      Theme.contrastRatio(theme.activePane, theme.background) should be >= 3.0
    }

    it should "show selected text more strongly than a selected row" in {
      val theme = bundled(name)
      Theme.contrastRatio(theme.textSelection.background, theme.background) should be >
        Theme.contrastRatio(theme.selection.background, theme.background)
    }
  }

  // WCAG's ratios flatter light text on dark pages, so a dark theme's small quiet text is held to more than 4.5:1.
  List("harbour-dark", "graphite-dark").foreach { name =>
    s"The $name theme's quiet text" should "be 7.5:1 or better on its page and its panels" in {
      val theme   = bundled(name)
      val comment = theme.colorFor(SyntaxElement.Comment).foreground

      Theme.contrastRatio(theme.muted, theme.background) should be >= 7.5
      Theme.contrastRatio(theme.muted, theme.panel.background) should be >= 7.5
      Theme.contrastRatio(comment, theme.background) should be >= 7.5
    }

    it should "still stand back from its body text" in {
      val theme = bundled(name)
      Theme.contrastRatio(theme.foreground, theme.background) should be >
        Theme.contrastRatio(theme.muted, theme.background) * 1.5
    }
  }

  "The high-contrast theme's accent" should "be 7:1 or better where it is text, leaving the caret as it was" in {
    val theme = bundled("high-contrast")
    Theme.contrastRatio(theme.accent, theme.background) should be >= 7.0
    Theme.contrastRatio(theme.accent, theme.panel.background) should be >= 7.0
    theme.cursor.argb shouldBe 0xffff0000
  }

  "A theme that names no colour for selected text" should "use its selected row's, and be saved without one" in {
    Theme.dark.textSelection shouldBe Theme.dark.selection
    ThemeConfigWriter.themeToConfig(Theme.dark).ui.textSelection shouldBe None
  }

  "A theme that names one" should "keep it when saved" in {
    val theme  = bundled("graphite-dark")
    val reread = loader.loadThemeFromString(ThemeConfigWriter.render(ThemeConfigWriter.themeToConfig(theme)))
    ConfigurableThemeManager.configToTheme(reread.unsafeRunSync()).map(_.textSelection) shouldBe Right(
      theme.textSelection
    )
  }
