package com.serenity.ui.fonts

import com.serenity.testkit.TestFontSpecs
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RoleFontResolutionSpec extends AnyFlatSpec with Matchers:

  private val toPhysical: String => String = {
    case "SansSerif"  => "Physical Sans"
    case "Monospaced" => "Physical Mono"
    case other        => other
  }

  "FontLoader.previewTextSpec" should "build the prose font in the resolved family" in {
    val config = FontLoader.FontConfig(textFontFamily = LogicalFontFamilies.SansSerif)
    FontLoader.previewTextSpec(config, toPhysical).family shouldBe "Physical Sans"
  }

  "FontLoader.previewUiSpec" should "build the UI font in the resolved family" in {
    val config = FontLoader.FontConfig(uiFontFamily = LogicalFontFamilies.SansSerif)
    FontLoader.previewUiSpec(config, toPhysical).family shouldBe "Physical Sans"
  }

  "FontLoader.previewCodeSpec" should "resolve a configured logical code family but leave the bundled one alone" in {
    FontLoader
      .previewCodeSpec(FontLoader.FontConfig(codeFontFamily = LogicalFontFamilies.Monospaced), toPhysical)
      .family shouldBe "Physical Mono"
    val bundled = FontLoader.previewCodeSpec(FontLoader.FontConfig(), _ => "never asked")
    bundled.family should not be "never asked"
  }

  it should "leave a family the user named alone" in {
    FontLoader
      .previewTextSpec(FontLoader.FontConfig(textFontFamily = "Georgia"), toPhysical)
      .family shouldBe "Georgia"
  }

  "TextStyle.styledFont" should "resolve the family a style overrides the base font with" in {
    val base  = TestFontSpecs.logical("Dialog", 12f)
    val style = TextStyle.normal.copy(fontFamily = Some(LogicalFontFamilies.Monospaced))
    FontDerivation.styled(base, style, _ => LogicalFontFamilies.Serif).family shouldBe LogicalFontFamilies.Serif
  }

  it should "keep the base font when a style names no family" in {
    val base = TestFontSpecs.logical("Dialog", 12f)
    FontDerivation.styled(base, TextStyle.normal, _ => "never asked").family shouldBe base.family
  }

  "FontFallback" should "keep the composite Dialog font as its last resort, unresolved" in {
    FontFallback(Vector("Georgia"), None).slotFamilies.last shouldBe LogicalFontFamilies.Dialog
  }
