package com.serenity.ui.skia

import java.awt.Font

import com.serenity.testkit.AwtFonts
import com.serenity.ui.fonts.FontDerivation
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A style that names a family is drawn in that family when something supplies it (a bundled face or an installed one),
  * and in the Dialog family's face when nothing does (#2660 step 4). Before, any family AWT did not list was Dialog.
  */
class NamedFamilyDrawSpec extends AnyFlatSpec with Matchers:

  private val base = AwtFonts.spec(Font(Font.SERIF, Font.PLAIN, 14))

  private def drawn(family: String): org.jetbrains.skia.Typeface =
    SkiaTypefaces.fontFor(FontDerivation.styled(base, TextStyle(fontFamily = Some(family)))).getTypeface

  "A style naming a bundled family" should "draw in that family, not in Dialog's" in
    List("Courier Prime", "Monaspace Neon").foreach { family =>
      withClue(s"$family: ") {
        drawn(family).getFamilyName shouldBe family
        drawn(family).getUniqueId should not be drawn("Dialog").getUniqueId
      }
    }

  "A style naming a family nothing supplies" should "draw in Dialog's face, as it always has" in {
    drawn("NoSuchFont").getUniqueId shouldBe drawn("Dialog").getUniqueId
  }

  "A family named by one of its localized names" should "draw in the family it is, as its English name does" in
    List("IPAゴシック" -> "IPAGothic", "文泉驛正黑" -> "WenQuanYi Zen Hei").foreach { (localized, english) =>
      assume(drawn(english).getFamilyName == english, s"$english is not installed here")
      withClue(s"$localized: ") {
        drawn(localized).getFamilyName shouldBe english
        drawn(localized).getUniqueId shouldBe drawn(english).getUniqueId
      }
    }
