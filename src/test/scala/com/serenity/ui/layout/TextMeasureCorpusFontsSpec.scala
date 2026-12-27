package com.serenity.ui.layout

import java.awt.Font
import java.awt.font.TextAttribute

import com.serenity.testkit.AwtFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Each corpus font's spec equals what [[AwtFonts.spec]] reads from the AWT font of the same bundled file, size and
  * ligature setting, so the corpus measures what it measured when it held AWT fonts (#2660).
  */
class TextMeasureCorpusFontsSpec extends AnyFlatSpec with Matchers:

  private def awtRead(resource: String, ligatures: Boolean): Font =
    val stream = getClass.getResourceAsStream(resource)
    val plain =
      try Font.createFont(Font.TRUETYPE_FONT, stream).deriveFont(14f)
      finally stream.close()
    if ligatures then plain.deriveFont(java.util.Map.of(TextAttribute.LIGATURES, TextAttribute.LIGATURES_ON))
    else plain

  private val awtFonts = Map(
    "courier_prime"            -> awtRead("/fonts/CourierPrime-Regular.ttf", ligatures = false),
    "courier_prime_bold"       -> awtRead("/fonts/CourierPrime-Bold.ttf", ligatures = false),
    "monaspace_neon"           -> awtRead("/fonts/MonaspaceNeon-Regular.otf", ligatures = false),
    "monaspace_neon_ligatures" -> awtRead("/fonts/MonaspaceNeon-Regular.otf", ligatures = true),
    "inter_subset"             -> awtRead("/fonts/Inter-Regular-Subset.ttf", ligatures = false),
    "inter_subset_ligatures"   -> awtRead("/fonts/Inter-Regular-Subset.ttf", ligatures = true)
  )

  "Every corpus font" should "have the spec read from the AWT font of its bundled file" in {
    TextMeasureCorpus.fonts.map(_.label).toSet shouldBe awtFonts.keySet
    TextMeasureCorpus.fonts.foreach { pinned =>
      withClue(s"${pinned.label}: ")(pinned.spec shouldBe AwtFonts.spec(awtFonts(pinned.label)))
    }
  }
