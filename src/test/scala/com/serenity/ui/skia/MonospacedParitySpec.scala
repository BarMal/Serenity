package com.serenity.ui.skia

import java.awt.font.TextAttribute
import java.awt.{Font, GraphicsEnvironment}
import java.nio.file.Paths

import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What AWT answers about a font and what the font spec's data and Skia answer, side by side (#2660, the last AWT font
  * dependency, PR 1). Nothing in production asks the new answers yet; the wiring PR switches the callers over with this
  * spec as its guard. AWT is the reference except where the owner accepted Skia as the source of truth: a font AWT
  * measures with integer metrics as proportional that Skia measures as monospaced.
  */
class MonospacedParitySpec extends AnyFlatSpec with Matchers:

  // The loader registers its bundled faces with AWT on first use, which adds families to the installed list below.
  locally(FontLoader.emojiFontFamily)
  locally(FontLoader.toolbarIconFont(14f))

  private def resource(name: String): Font =
    Font.createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource(s"/fonts/$name").toURI).toFile)

  private val installed = GraphicsEnvironment.getLocalGraphicsEnvironment.getAvailableFontFamilyNames.toList

  private val fonts: List[(String, Font)] =
    List(
      "bundled code"             -> FontLoader.previewCodeFont(FontConfig(fontSize = 14f, enableLigatures = false)),
      "bundled code, ligatures"  -> FontLoader.previewCodeFont(FontConfig(fontSize = 14f, enableLigatures = true)),
      "Courier Prime"            -> resource("CourierPrime-Regular.ttf").deriveFont(14f),
      "Courier Prime bold"       -> resource("CourierPrime-Bold.ttf").deriveFont(14f)
    ) ++ (List("Monospaced", "SansSerif", "Serif", "Dialog", "DialogInput", "NoSuchFont") ++ installed).distinct
      .map(family => family -> Font(family, Font.PLAIN, 14))

  /** Skia measures these as monospaced where AWT's integer metrics say proportional; accepted by the owner. */
  private val acceptedSkiaMonospaced = Set("WenQuanYi Zen Hei Mono")

  "Skia's monospaced test" should "classify every font as AWT does, bar the one accepted difference" in {
    val differing = for
      (name, awt) <- fonts
      expected = FontLoader.isMonospacedFont(awt)
      actual   = TestMeasure.measurer.isMonospaced(FontSpec.fromAwt(awt))
      if expected != actual
    yield (name, expected, actual)
    val unexpected = differing.filterNot((name, expected, actual) => acceptedSkiaMonospaced(name) && !expected && actual)
    withClue(s"of ${fonts.size} fonts, ${unexpected.size} differ: $unexpected\n")(unexpected shouldBe Nil)
  }

  it should "call the bundled code font and the logical monospaced families monospaced, and a sans-serif one not" in {
    val byName = fonts.toMap
    List("bundled code", "bundled code, ligatures", "Courier Prime", "Monospaced", "DialogInput").foreach { name =>
      withClue(s"$name: ")(TestMeasure.measurer.isMonospaced(FontSpec.fromAwt(byName(name))) shouldBe true)
    }
    List("SansSerif", "Serif", "Dialog", "NoSuchFont").foreach { name =>
      withClue(s"$name: ")(TestMeasure.measurer.isMonospaced(FontSpec.fromAwt(byName(name))) shouldBe false)
    }
  }

  private def withAttributes(font: Font, attributes: (TextAttribute, AnyRef)*): Font =
    font.deriveFont(java.util.Map.of[TextAttribute, AnyRef]().pipe(_ => attributes.toMap.asJava))

  import scala.jdk.CollectionConverters.*
  import scala.util.chaining.*

  "A font spec's layout attributes read from its data" should "be what AWT reports, for the fonts and attributes the app sets" in {
    val bases = List(Font("Serif", Font.PLAIN, 14), Font("Monospaced", Font.BOLD, 14), resource("CourierPrime-Regular.ttf"))
    val variants = List(
      "plain"                  -> Nil,
      "ligatures"              -> List(TextAttribute.LIGATURES -> TextAttribute.LIGATURES_ON),
      "strikethrough"          -> List(TextAttribute.STRIKETHROUGH -> TextAttribute.STRIKETHROUGH_ON),
      "ligatures, strikethrough" -> List(
        TextAttribute.LIGATURES     -> TextAttribute.LIGATURES_ON,
        TextAttribute.STRIKETHROUGH -> TextAttribute.STRIKETHROUGH_ON
      )
    )
    val wrong = for
      base               <- bases
      (name, attributes) <- variants
      font     = withAttributes(base, attributes*)
      expected = font.hasLayoutAttributes
      actual   = FontSpec.fromAwt(font).carriesLayoutAttributes
      if expected != actual
    yield s"${base.getFamily} / $name: AWT $expected, data $actual"
    wrong shouldBe Nil
  }
