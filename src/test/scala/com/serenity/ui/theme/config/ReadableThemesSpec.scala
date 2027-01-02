package com.serenity.ui.theme.config

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.{ColourDifference, ColourVision}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.renderer.RendererHighlights
import com.serenity.ui.theme.{SyntaxElement, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a theme has to keep to be read for hours and by people with any colour vision, for the themes built to it.
  * Colours are told apart by CIEDE2000, where 10 is a difference seen at a glance.
  */
class ReadableThemesSpec extends AnyFlatSpec with Matchers:

  import Theme.contrastRatio

  private val families = List(
    "vellum",
    "basalt",
    "pewter",
    "cinder",
    "chalk",
    "loam",
    "sorbet",
    "broadsheet",
    "phosphor",
    "glasshouse",
    "voltage"
  )

  private val names = List("paper-dark", "harbour-light", "graphite-light", "high-contrast-light") ++
    families.flatMap(family => List(s"$family-light", s"$family-dark"))

  /** Graphite leaves strings in the text's colour, in both its forms: their quotation marks show them. */
  private val plainStrings = Set("graphite-light")

  private val Apart       = 9.5
  private val GroundApart = 6.0

  private val loader = ThemeConfigLoader()

  private def isDark(theme: Theme): Boolean =
    Theme.luminance(theme.background) < Theme.EqualContrastLuminanceThreshold

  private def apart(first: RenderColor, second: RenderColor): Double = ColourDifference.between(first, second)

  private def shortfalls(measured: List[(String, Double)], minimum: Double): List[String] =
    measured.collect { case (what, value) if value < minimum => f"$what%s: $value%.2f, needs $minimum%.1f" }

  private def pairs[A](items: List[A]): List[(A, A)] =
    items.combinations(2).collect { case List(first, second) => (first, second) }.toList

  names.foreach { name =>
    lazy val theme = ConfigurableThemeManager(loader).loadThemeByName(name).unsafeRunSync()

    def syntax(element: SyntaxElement): RenderColor = theme.colorFor(element).foreground

    s"The $name theme" should "be offered, and load under its own name" in {
      loader.listBundledThemes.unsafeRunSync() should contain(name)
      theme.name shouldBe name
      isDark(theme) shouldBe name.endsWith("-dark")
    }

    it should "set body text at 10:1 or better, and quiet text at 5.4:1, or 7:1 on a dark page" in {
      val grounds = List("page" -> theme.background, "panel" -> theme.panel.background)
      // WCAG's ratios flatter light text on dark pages, so quiet text there is held to more.
      val quiet    = if isDark(theme) then 7.0 else 5.4
      val onPanels = if isDark(theme) then 6.5 else 4.8
      shortfalls(grounds.map((ground, colour) => s"text on $ground" -> contrastRatio(theme.foreground, colour)), 9.0) ++
        shortfalls(List("text on page" -> contrastRatio(theme.foreground, theme.background)), 10.0) ++
        shortfalls(List("muted on page" -> contrastRatio(theme.muted, theme.background)), quiet) ++
        shortfalls(
          List("muted on panel" -> contrastRatio(theme.muted, theme.panel.background)),
          onPanels
        ) shouldBe empty
    }

    it should "set every other text at 4.5:1 or better on its ground" in {
      val onPage = SyntaxElement.values.toList
        .filterNot(element => element == SyntaxElement.Whitespace || element == SyntaxElement.Error)
        .map(element => s"$element" -> contrastRatio(syntax(element), theme.background))
      val statuses =
        List("error" -> theme.error, "warning" -> theme.warning, "info" -> theme.info, "added" -> theme.added)
      val onGrounds = statuses.flatMap((status, token) =>
        List(
          s"$status on its ground" -> contrastRatio(token.foreground, token.background),
          s"$status on page"       -> contrastRatio(token.foreground, theme.background),
          s"text on $status"       -> contrastRatio(theme.foreground, token.background)
        )
      )
      val chosen = List(
        "selected text"      -> contrastRatio(theme.textSelection.foreground, theme.textSelection.background),
        "selected row"       -> contrastRatio(theme.selection.foreground, theme.selection.background),
        "menu item"          -> contrastRatio(theme.menuItem.foreground, theme.menuItem.background),
        "accent on panel"    -> contrastRatio(theme.accent, theme.panel.background),
        "text on find match" -> contrastRatio(theme.foreground, RendererHighlights.findMatchBackground(theme))
      )
      shortfalls(onPage ++ onGrounds ++ chosen, 4.5) shouldBe empty
    }

    it should "draw its caret, focus and active pane at 3:1 or better" in {
      shortfalls(
        List(
          "caret on page"          -> contrastRatio(theme.cursor, theme.background),
          "caret on selected text" -> contrastRatio(theme.cursor, theme.textSelection.background),
          // Find's field is drawn as a selected row, with a caret in it.
          "caret on selected row" -> contrastRatio(theme.cursor, theme.selection.background),
          "focus on page"         -> contrastRatio(theme.focus, theme.background),
          "focus on panel"        -> contrastRatio(theme.focus, theme.panel.background),
          "focus on selected row" -> contrastRatio(theme.focus, theme.selection.background),
          "active pane on page"   -> contrastRatio(theme.activePane, theme.background)
        ),
        3.0
      ) shouldBe empty
    }

    it should "keep neighbouring syntax colours apart" in {
      import SyntaxElement.*
      val coloured = List(Normal, Keyword, String, Comment, Number, Type)
      val excused  = if plainStrings(name) then Set(Set(Normal, String)) else Set.empty[Set[SyntaxElement]]
      shortfalls(
        pairs(coloured).filterNot((first, second) => excused(Set(first, second))).map { (first, second) =>
          s"$first and $second" -> apart(syntax(first), syntax(second))
        },
        Apart
      ) shouldBe empty
    }

    it should "keep a selection, a find match, the current one and the focus colour apart" in {
      val find    = RendererHighlights.findMatchBackground(theme)
      val current = RendererHighlights.currentFindMatchBackground(theme)
      val grounds = List("page" -> theme.background, "selection" -> theme.textSelection.background) ++
        List("match" -> find, "current match" -> current)
      shortfalls(
        pairs(grounds).map { case ((first, a), (second, b)) => s"$first and $second" -> apart(a, b) } ++
          List("focus and accent" -> apart(theme.focus, theme.accent)),
        Apart
      ) shouldBe empty
    }

    ColourVision.values.foreach { vision =>
      it should s"tell errors, warnings and added text apart in ${vision.toString.toLowerCase} vision" in {
        def seen(first: RenderColor, second: RenderColor) = apart(vision.seen(first), vision.seen(second))

        val (error, warning, added) = (theme.error.foreground, theme.warning.foreground, theme.added.foreground)
        shortfalls(
          List(
            "error and warning" -> seen(error, warning),
            "error and added"   -> seen(error, added),
            "warning and added" -> seen(warning, added),
            "error and text"    -> seen(error, theme.foreground)
          ),
          Apart
        ) shouldBe empty
        // High contrast keeps both grounds the page's; − and + tell the lines apart in every theme.
        if theme.error.background != theme.background then
          shortfalls(
            List("removed and added grounds" -> seen(theme.error.background, theme.added.background)),
            GroundApart
          ) shouldBe empty
      }
    }
  }
