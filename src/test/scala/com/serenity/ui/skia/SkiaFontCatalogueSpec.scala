package com.serenity.ui.skia

import com.serenity.ui.fonts.{FontFamilyCatalog, FontLoader, LogicalFontFamilies}
import org.jetbrains.skia.{Font, FontMgr, Rect}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class SkiaFontCatalogueSpec extends AnyFlatSpec with Matchers:

  private val catalogue: FontFamilyCatalog = SkiaFontCatalogue.catalogue

  private val roles = List("monospace" -> catalogue.monospace, "text" -> catalogue.text, "ui" -> catalogue.ui)

  "SkiaFontCatalogue" should "offer the bundled code family first among the monospace families" in {
    catalogue.monospace.headOption shouldBe Some(FontLoader.BundledCodeFontFamily)
  }

  it should "offer the bundled prose families first, then the logical sans-serif family, among the text families" in {
    catalogue.text.take(8) shouldBe List(
      "Noto Sans",
      "Noto Serif",
      "Courier Prime",
      "Literata",
      "Newsreader",
      "IBM Plex Mono",
      "JetBrains Mono",
      LogicalFontFamilies.SansSerif
    )
  }

  it should "offer the UI the same families as the prose" in {
    catalogue.ui shouldBe catalogue.text
  }

  it should "list no blank name and no family twice, whatever the case" in
    roles.foreach { (role, families) =>
      withClue(s"$role: ") {
        families.filter(_.isBlank) shouldBe Nil
        families.map(_.toLowerCase).distinct shouldBe families.map(_.toLowerCase)
      }
    }

  it should "list no family as both monospace and proportional but the two bundled for both" in {
    catalogue.monospace.intersect(catalogue.text) shouldBe List("IBM Plex Mono", "JetBrains Mono")
    catalogue.monospace.map(_.toLowerCase).intersect(catalogue.text.map(_.toLowerCase)) shouldBe
      List("ibm plex mono", "jetbrains mono")
  }

  it should "list an installed family under the name its own face reports, not a localized alias of it" in {
    val manager = FontMgr.Companion.getDefault()
    val aliases = roles.flatMap { (_, families) =>
      families.filterNot(isLogicalOrBundled).flatMap { family =>
        Option(manager.matchFamily(family)).filter(_.count() > 0).flatMap(set => Option(set.getTypeface(0))).collect {
          case face if !face.getFamilyName.equalsIgnoreCase(family) => family -> face.getFamilyName
        }
      }
    }
    aliases shouldBe Nil
  }

  it should "list only families Skia can open" in {
    val manager = FontMgr.Companion.getDefault()
    val unknown =
      roles.flatMap((_, families) => families.filterNot(isLogicalOrBundled).filter(manager.matchFamily(_) == null))
    unknown shouldBe Nil
  }

  it should "leave out a family that cannot draw plain Latin text" in {
    val blank = roles.flatMap((_, families) => families).distinct.flatMap { family =>
      val face    = SkiaTypefaces.typefaceFor(SkiaTypefaces.TypefaceKey(family, bold = false, italic = false))
      val font    = new Font(face, 20f)
      val missing = "AaGgQqZz09".filter(char => font.getUTF32Glyph(char.toInt) == 0 || inkOf(font, char).isEmpty)
      Option.when(missing.nonEmpty)(family -> missing)
    }
    blank shouldBe Nil
  }

  private def inkOf(font: Font, char: Char): Rect = font.measureText(char.toString, null)

  private def isLogicalOrBundled(family: String): Boolean =
    LogicalFontFamilies.Logical.contains(family) || family == FontLoader.BundledCodeFontFamily
