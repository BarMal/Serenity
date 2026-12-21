package com.serenity.ui.skia

import java.awt.{Font, GraphicsEnvironment}

import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontDerivation, FontLoader}
import com.serenity.ui.renderer.FontSpec
import org.jetbrains.skia.FontMgr
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The bundled fonts are Skia's, drawn by name from the bundle, and AWT is told nothing of them (#2660, the last AWT
  * font dependency, PR 6). The loader used to register them with AWT, which made their families appear in AWT's list
  * and so survive `FontDerivation`'s "a family AWT does not list is Dialog"; the family names are now what the bundle's
  * files say they are, and the derivation keeps them without AWT's list.
  */
class BundledFontsWithoutAwtSpec extends AnyFlatSpec with Matchers:

  private def resource(name: String): Font =
    Font.createFont(Font.TRUETYPE_FONT, getClass.getResourceAsStream(s"/fonts/$name"))

  private def installedInSkia(family: String): Boolean =
    Option(FontMgr.Companion.getDefault().matchFamily(family)).exists(_.count() > 0)

  private val base = FontSpec("Serif", "Serif", 14f, false, false, false, false)

  "The bundled family names" should "be the families of the files they come from" in {
    FontLoader.emojiFontFamily shouldBe Some(resource("NotoEmoji-Regular.ttf").getFamily)
    FontLoader.emojiFontFamily shouldBe Some(resource("NotoEmoji-Bold.ttf").getFamily)
    FontLoader.toolbarIconFontFamily shouldBe Some(resource("MaterialIconsRound-Regular.otf").getFamily)
    FontLoader.previewCodeSpec(FontConfig()).family shouldBe resource(
      "MonaspaceNeonVarVF[wght,wdth,slnt].ttf"
    ).getFamily
  }

  "Asking for the bundled families" should "register nothing with AWT" in {
    assume(!installedInSkia("Noto Emoji") && !installedInSkia("Material Icons Round"), "installed on this machine")
    val _ = (FontLoader.emojiFontFamily, FontLoader.toolbarIconFontFamily, FontLoader.previewCodeSpec(FontConfig()))
    val listed = GraphicsEnvironment.getLocalGraphicsEnvironment.getAvailableFontFamilyNames.toSet
    listed should not contain "Noto Emoji"
    listed should not contain "Material Icons Round"
  }

  "A fallback in the bundled emoji or icon family" should "keep the family, which AWT's list no longer vouches for" in {
    FontLoader.emojiFontFamily.foreach(family => FontDerivation.fallback(base, family).family shouldBe family)
    FontLoader.toolbarIconFontFamily.foreach(family => FontDerivation.fallback(base, family).family shouldBe family)
  }

  "The bundled emoji family in Skia" should "draw bold with its own Bold face, not by emboldening the Regular" in
    FontLoader.emojiFontFamily.foreach { family =>
      val bold = SkiaTypefaces.fontFor(base.copy(family = family, faceName = family, bold = true))
      bold.getTypeface.getFamilyName shouldBe family
      bold.isEmboldened shouldBe false
    }
