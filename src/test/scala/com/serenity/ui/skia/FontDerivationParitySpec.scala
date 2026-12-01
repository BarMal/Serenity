package com.serenity.ui.skia

import java.awt.{Font, GraphicsEnvironment}
import java.nio.file.Paths

import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontDerivation, FontLoader}
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The font a style or a fallback family derives is the one AWT derived when the derivation replaced it: the fields a
  * spec carries and the Skia font each draws are equal to the rows frozen in `derivation/expected-fonts.tsv` over every
  * base font and style below. The rows were generated from AWT's own derivation on master before it was removed (#2660
  * step 3). A base or family named after an installed system font cannot be frozen, so those are held to the rules the
  * rows show instead.
  */
class FontDerivationParitySpec extends AnyFlatSpec with Matchers:

  private def resource(name: String): Font =
    Font.createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource(s"/fonts/$name").toURI).toFile)

  // The loader registers its bundled emoji and icon faces with AWT the first time they are asked for, which changes the families
  // AWT lists after fonts have already been derived; the derivation has to follow that.
  locally(FontDerivation.fallback(FontSpec.fromAwt(Font("Dialog", Font.PLAIN, 12)), "Dialog"))
  locally(FontLoader.emojiFontFamily)
  locally(FontLoader.toolbarIconFont(14f))

  private val installed = GraphicsEnvironment.getLocalGraphicsEnvironment.getAvailableFontFamilyNames.toList
  private val system =
    installed.find(name => name.startsWith("DejaVu Sans") && !name.contains("Mono")).getOrElse("DejaVu Sans")

  private val bases: List[(String, Font)] = List(
    "bundled-code, ligatures" -> FontLoader.previewCodeFont(FontConfig(fontSize = 14f, enableLigatures = true)),
    "bundled-code"            -> FontLoader.previewCodeFont(FontConfig(fontSize = 14f, enableLigatures = false)),
    "courier-prime"           -> resource("CourierPrime-Regular.ttf").deriveFont(14f),
    "Monospaced"              -> Font("Monospaced", Font.PLAIN, 14),
    "SansSerif"               -> Font("SansSerif", Font.PLAIN, 14),
    "Serif"                   -> Font("Serif", Font.PLAIN, 14),
    "Dialog"                  -> Font("Dialog", Font.PLAIN, 14),
    "system"                  -> Font(system, Font.PLAIN, 14),
    "system bold"             -> Font(system, Font.BOLD, 14),
    "missing family"          -> Font("NoSuchFont", Font.PLAIN, 14)
  )

  private val styles: List[(String, TextStyle)] = List(
    "normal"                      -> TextStyle.normal,
    "bold"                        -> TextStyle.bold,
    "italic"                      -> TextStyle.italic,
    "bold italic"                 -> TextStyle.boldItalic,
    "underlined"                  -> TextStyle.underlined,
    "strikethrough"               -> TextStyle(isStrikethrough = true),
    "shadowed"                    -> TextStyle(isShadowed = true),
    "size 22"                     -> TextStyle(fontSize = Some(22f)),
    "size 0.2"                    -> TextStyle(fontSize = Some(0.2f)),
    "bold, size 18"               -> TextStyle(isBold = true, fontSize = Some(18f)),
    "family Monospaced"           -> TextStyle(fontFamily = Some("Monospaced")),
    "family monospaced (case)"    -> TextStyle(fontFamily = Some("monospaced")),
    "family SansSerif, bold"      -> TextStyle(fontFamily = Some("SansSerif"), isBold = true),
    "family Serif, italic"        -> TextStyle(fontFamily = Some("Serif"), isItalic = true),
    "family Courier Prime"        -> TextStyle(fontFamily = Some("Courier Prime")),
    "family Courier Prime, bold"  -> TextStyle(fontFamily = Some("Courier Prime"), isBold = true),
    "family missing"              -> TextStyle(fontFamily = Some("NoSuchFont")),
    "family Monaspace Neon, bold" -> TextStyle(fontFamily = Some("Monaspace Neon"), isBold = true),
    "family installed"            -> TextStyle(fontFamily = Some(system), isBold = true, isItalic = true)
  )

  private val fallbackFamilies = List("Noto Color Emoji", "Noto Emoji", "Dialog", "NoSuchFont", "Material Icons Round")

  private val frozenBases = bases.filterNot(_._1.startsWith("system")).map(_._1).toSet

  private val frozen: Map[String, String] =
    scala.io.Source
      .fromResource("derivation/expected-fonts.tsv")
      .getLines()
      .map(_.split("\t", 4))
      .map(cells => s"${cells(0)}\t${cells(1)}\t${cells(2)}" -> cells(3))
      .toMap

  /** What a spec carries that a surface reads, and what Skia then draws it as, apart from which typeface it picked. */
  private def seen(spec: FontSpec): String =
    val font = SkiaTypefaces.fontFor(spec)
    List(
      spec.family,
      spec.sizePt,
      spec.bold,
      spec.italic,
      spec.ligatures,
      spec.strikethrough,
      font.isEmboldened,
      font.getSkewX,
      font.getSize
    ).mkString("\t")

  "A styled font derived from data" should "be the one frozen from AWT, for every base font and style" in {
    val mismatches = for
      (baseName, awt)    <- bases if frozenBases(baseName)
      (styleName, style) <- styles if !style.fontFamily.contains(system)
      expected = frozen(s"styled\t$baseName\t$styleName")
      actual   = seen(FontDerivation.styled(FontSpec.fromAwt(awt), style))
      if expected != actual
    yield s"$baseName / $styleName\n    frozen: $expected\n    data:   $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }

  it should "keep an installed family and take the style's weight and slant, and a style with no weight is plain, whatever the base was" in {
    val base      = FontSpec.fromAwt(Font(system, Font.PLAIN, 14))
    val named     = FontDerivation.styled(base, TextStyle(fontFamily = Some(system), isBold = true, isItalic = true))
    val unstyled  = FontDerivation.styled(FontSpec.fromAwt(Font(system, Font.BOLD, 14)), TextStyle.normal)
    val withStyle = FontDerivation.styled(base, TextStyle.boldItalic)
    List(named, unstyled, withStyle).foreach(_.family shouldBe system)
    List(named, withStyle).foreach(spec => (spec.bold, spec.italic) shouldBe (true, true))
    unstyled.bold shouldBe false
  }

  "A fallback font derived from data" should "be the one frozen from AWT, for every base font, family and ligature setting" in {
    val mismatches = for
      (baseName, awt) <- bases if frozenBases(baseName)
      family          <- fallbackFamilies
      ligaturesOn     <- List(false, true)
      expected = frozen(s"fallback\t$baseName\t$family / ligatures $ligaturesOn")
      actual   = seen(FontDerivation.fallback(FontSpec.fromAwt(awt), family, ligaturesOn))
      if expected != actual
    yield s"$baseName / $family / ligatures $ligaturesOn\n    frozen: $expected\n    data:   $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }
