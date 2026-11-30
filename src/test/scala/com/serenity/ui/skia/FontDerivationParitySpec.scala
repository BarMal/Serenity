package com.serenity.ui.skia

import java.awt.{Font, GraphicsEnvironment}
import java.nio.file.Paths

import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{AwtFontStyling, FontDerivation, FontFallback, FontLoader}
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The font a style or a fallback family derives is the same whether AWT derives it or the spec's own data does: the
  * fields a spec carries and the Skia font each draws are equal over every base font and style below. AWT is the
  * reference; this is what lets the derivation stop asking it.
  */
class FontDerivationParitySpec extends AnyFlatSpec with Matchers:

  private def resource(name: String): Font =
    Font.createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource(s"/fonts/$name").toURI).toFile)

  // The loader registers its bundled emoji faces with AWT the first time they are asked for, which changes the families
  // AWT lists after fonts have already been derived; the derivation has to follow that.
  locally(FontDerivation.fallback(FontSpec.fromAwt(Font("Dialog", Font.PLAIN, 12)), "Dialog"))
  locally(FontLoader.emojiFontFamily)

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

  /** What a spec carries that a surface reads, and what Skia then draws it as. */
  private def seen(spec: FontSpec): String =
    val font = SkiaTypefaces.fontFor(spec)
    s"${spec.family} ${spec.sizePt} bold=${spec.bold} italic=${spec.italic} ligatures=${spec.ligatures} " +
      s"strike=${spec.strikethrough} -> typeface ${font.getTypeface.getUniqueId} ${font.getTypeface.getFamilyName} " +
      s"emboldened=${font.isEmboldened} skew=${font.getSkewX} size=${font.getSize}"

  "A styled font derived from data" should "be the one AWT derives, for every base font and style" in {
    val mismatches = for
      (baseName, awt)    <- bases
      (styleName, style) <- styles
      base     = FontSpec.fromAwt(awt)
      expected = seen(FontSpec.fromAwt(AwtFontStyling.styledFont(awt, style)))
      actual   = seen(FontDerivation.styled(base, style))
      if expected != actual
    yield s"$baseName / $styleName\n    AWT:  $expected\n    data: $actual"
    withClue(s"${mismatches.size} of ${bases.size * styles.size} differ:\n${mismatches.mkString("\n")}\n")(
      mismatches shouldBe Nil
    )
  }

  "A fallback font derived from data" should "be the one AWT derives, for every base font, family and ligature setting" in {
    val mismatches = for
      (baseName, awt) <- bases
      family          <- fallbackFamilies
      ligaturesOn     <- List(false, true)
      base     = FontSpec.fromAwt(awt)
      expected = seen(FontSpec.fromAwt(FontFallback.matching(awt, Font(family, awt.getStyle, 1), ligaturesOn)))
      actual   = seen(FontDerivation.fallback(base, family, ligaturesOn))
      if expected != actual
    yield s"$baseName / $family / ligatures $ligaturesOn\n    AWT:  $expected\n    data: $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }
