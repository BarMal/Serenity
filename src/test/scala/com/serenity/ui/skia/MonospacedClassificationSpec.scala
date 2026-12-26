package com.serenity.ui.skia

import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which fonts Skia measures as monospaced: the bundled code fonts and the logical monospaced families are, a
  * sans-serif, serif or unknown family is not.
  */
class MonospacedClassificationSpec extends AnyFlatSpec with Matchers:

  "Skia's monospaced test" should "call the bundled code font and the logical monospaced families monospaced, and a sans-serif one not" in {
    val monospaced = List(
      "bundled code"            -> FontLoader.previewCodeSpec(FontConfig(fontSize = 14f, enableLigatures = false)),
      "bundled code, ligatures" -> FontLoader.previewCodeSpec(FontConfig(fontSize = 14f, enableLigatures = true)),
      "Courier Prime"           -> FontLoader.logicalSpec("Courier Prime", 14f),
      "Monospaced"              -> FontLoader.logicalSpec("Monospaced", 14f),
      "DialogInput"             -> FontLoader.logicalSpec("DialogInput", 14f)
    )
    val proportional =
      List("SansSerif", "Serif", "Dialog", "NoSuchFont").map(family => family -> FontLoader.logicalSpec(family, 14f))
    monospaced.foreach((name, spec) => withClue(s"$name: ")(TestMeasure.measurer.isMonospaced(spec) shouldBe true))
    proportional.foreach((name, spec) => withClue(s"$name: ")(TestMeasure.measurer.isMonospaced(spec) shouldBe false))
  }
