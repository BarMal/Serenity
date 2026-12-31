package com.serenity.ui.fonts

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader.FontConfig
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The font lists of a frontend that publishes none of its own, which is the terminal: the names the application knows,
  * and the machine's families where fontconfig can list them. Neither AWT nor Skia is asked.
  */
class FontFamilyCatalogSpec extends AnyFlatSpec with Matchers:

  private val named = FontFamilyCatalog.machine(None)

  private def listing(families: Fontconfig.Listed*): FontFamilyCatalog =
    FontFamilyCatalog.machine(Some(families.toList))

  "A machine's catalogue" should "offer the application's own families first, then the machine's by pitch" in {
    val catalogue =
      listing(Fontconfig.Listed("Hack", fixedPitch = true), Fontconfig.Listed("Inter", fixedPitch = false))

    catalogue.monospace shouldBe List(
      FontLoader.BundledCodeFontFamily,
      "IBM Plex Mono",
      "JetBrains Mono",
      "Monospaced",
      "Hack"
    )
    catalogue.text shouldBe List(
      "Noto Sans",
      "Noto Serif",
      "Courier Prime",
      "Literata",
      "Newsreader",
      "IBM Plex Mono",
      "JetBrains Mono",
      "SansSerif",
      "Serif",
      "Inter"
    )
    catalogue.ui shouldBe catalogue.text
  }

  it should "offer a family once, whatever case it is listed in" in {
    listing(Fontconfig.Listed("noto sans", fixedPitch = false)).text shouldBe named.text
  }

  it should "keep a bundled family in its own list, whatever its installed copy's pitch" in {
    val catalogue = listing(Fontconfig.Listed("Courier Prime", fixedPitch = true))

    catalogue.monospace shouldBe named.monospace
    catalogue.text shouldBe named.text
  }

  it should "offer only the families the application names where the machine's cannot be listed" in {
    named.monospace shouldBe List(FontLoader.BundledCodeFontFamily, "IBM Plex Mono", "JetBrains Mono", "Monospaced")
    named.text shouldBe List(
      "Noto Sans",
      "Noto Serif",
      "Courier Prime",
      "Literata",
      "Newsreader",
      "IBM Plex Mono",
      "JetBrains Mono",
      "SansSerif",
      "Serif"
    )
    listing().text shouldBe named.text
  }

  it should "ask the machine once, and only when a list is wanted" in {
    val asked = new AtomicInteger(0)
    val catalogue = FontFamilyCatalog.machine {
      val _ = asked.incrementAndGet()
      Some(List(Fontconfig.Listed("Inter", fixedPitch = false)))
    }
    asked.get shouldBe 0
    val _ = (catalogue.monospace, catalogue.text, catalogue.ui)
    asked.get shouldBe 1
  }

  "A family missing from the catalogue" should "be reported when the machine's families are listed" in {
    val catalogue = listing(Fontconfig.Listed("Hack", fixedPitch = true))
    FontLoader.missingFamilies(FontConfig(codeFontFamily = "Menlo"), catalogue) shouldBe List("code font 'Menlo'")
    FontLoader.missingFamilies(FontConfig(codeFontFamily = "hack"), catalogue) shouldBe Nil
  }

  it should "not be reported when they cannot be, since it may well be installed" in {
    FontLoader.missingFamilies(FontConfig(codeFontFamily = "Menlo"), named) shouldBe Nil
  }

  "This machine's catalogue" should "list only code fonts Skia also finds monospaced" in {
    val code = FontFamilyCatalog.system.monospace.filterNot(_ == FontLoader.BundledCodeFontFamily)
    val proportional =
      code.filterNot(family => TestMeasure.measurer.isMonospaced(FontLoader.logicalSpec(family, 12f)))
    proportional shouldBe Nil
  }

  it should "list only families that give usable cells" in
    (FontFamilyCatalog.system.monospace ++ FontFamilyCatalog.system.text).foreach { family =>
      withClue(s"$family: ")(TestMeasure.cellMetrics(FontLoader.logicalSpec(family, 12f)).isValid shouldBe true)
    }
