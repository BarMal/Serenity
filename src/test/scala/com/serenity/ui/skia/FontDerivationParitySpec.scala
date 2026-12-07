package com.serenity.ui.skia

import java.awt.{Font, GraphicsEnvironment}
import java.nio.file.Paths

import com.serenity.testkit.AwtFonts
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontDerivation, FontLoader}
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The font a style or a fallback family derives is the one AWT derived when the derivation replaced it: the fields a
  * spec carries and the Skia font each draws are equal to the rows frozen in `derivation/expected-fonts.tsv` over every
  * base font and style below. The rows were generated from AWT's own derivation on master before it was removed (#2660
  * step 3). Only what does not depend on the machine's fonts is frozen: a row whose family the machine resolves or
  * lists (a style naming a logical family, the colour-emoji fallback, a base named after an installed font) is held to
  * the rule the derivation follows instead, and the Skia draw columns are frozen only for the bundled families, whose
  * faces ship with the app; for any other family, which face Skia finds and whether it must embolden or skew depends on
  * what is installed.
  */
class FontDerivationParitySpec extends AnyFlatSpec with Matchers:

  private def resource(name: String): Font =
    Font.createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource(s"/fonts/$name").toURI).toFile)

  // The loader registers its bundled emoji and icon faces with AWT the first time they are asked for, which changes the families
  // AWT lists after fonts have already been derived; the derivation has to follow that.
  locally(FontDerivation.fallback(AwtFonts.spec(Font("Dialog", Font.PLAIN, 12)), "Dialog"))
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

  private val machineResolved =
    Set("family Monospaced", "family monospaced (case)", "family SansSerif, bold", "family Serif, italic")

  // Step 4 (#2660): a style naming a family keeps the name, where AWT made an unlisted family Dialog.
  private val namedFamily = Map(
    "family Courier Prime"        -> ("Courier Prime", false),
    "family Courier Prime, bold"  -> ("Courier Prime", true),
    "family missing"              -> ("NoSuchFont", false),
    "family Monaspace Neon, bold" -> ("Monaspace Neon", true)
  )

  private val bundledFamilies = Set("Monaspace Neon", "Monaspace Neon Var", "Courier Prime")

  private val frozen: Map[String, String] =
    scala.io.Source
      .fromResource("derivation/expected-fonts.tsv")
      .getLines()
      .map(_.split("\t", 4))
      .map(cells => s"${cells(0)}\t${cells(1)}\t${cells(2)}" -> cells(3))
      .toMap

  private val dataColumns = 6

  /** The columns a spec carries, then (for a bundled family only) the Skia font they draw as. */
  private def seen(spec: FontSpec): String =
    val own = List(spec.family, spec.sizePt, spec.bold, spec.italic, spec.ligatures, spec.strikethrough)
    val drawn =
      if bundledFamilies(spec.family) then
        val font = SkiaTypefaces.fontFor(spec)
        List(font.isEmboldened, font.getSkewX, font.getSize)
      else Nil
    (own ++ drawn).mkString("\t")

  private def frozenView(row: String): String =
    val cells = row.split("\t").toList
    (if bundledFamilies(cells.head) then cells else cells.take(dataColumns)).mkString("\t")

  private val awtListed: Set[String] =
    (installed ++ List("Dialog", "DialogInput", "Monospaced", "SansSerif", "Serif")).map(_.toLowerCase).toSet

  private def familyAwtDraws(family: String): String = if awtListed(family.toLowerCase) then family else "Dialog"

  "A styled font derived from data" should "be the one frozen from AWT, for every base font and style" in {
    val mismatches = for
      (baseName, awt)    <- bases if frozenBases(baseName)
      (styleName, style) <- styles if !style.fontFamily.contains(system) && !machineResolved(styleName) &&
        !namedFamily.contains(styleName)
      expected = frozenView(frozen(s"styled\t$baseName\t$styleName"))
      actual   = seen(FontDerivation.styled(AwtFonts.spec(awt), style))
      if expected != actual
    yield s"$baseName / $styleName\n    frozen: $expected\n    data:   $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }

  it should "name the family a style asks for as the machine resolves it, when AWT lists that family, else Dialog" in {
    val styled = List(
      (TextStyle(fontFamily = Some("Monospaced")), false, false),
      (TextStyle(fontFamily = Some("monospaced")), false, false),
      (TextStyle(fontFamily = Some("SansSerif"), isBold = true), true, false),
      (TextStyle(fontFamily = Some("Serif"), isItalic = true), false, true)
    )
    val wrong = for
      (_, awt)              <- bases
      (style, bold, italic) <- styled
      result = FontDerivation.styled(AwtFonts.spec(awt), style)
      expected = (
        familyAwtDraws(com.serenity.ui.fonts.LogicalFontFamilies.system.resolve(style.fontFamily.getOrElse(""))),
        14.0f,
        bold,
        italic,
        false,
        false
      )
      if (result.family, result.sizePt, result.bold, result.italic, result.ligatures, result.strikethrough) != expected
    yield s"$style over ${awt.getFamily}: $result"
    wrong shouldBe Nil
  }

  it should "keep the family a style names, whichever base it is over, which AWT did only for a family it lists" in {
    val wrong = for
      (baseName, awt)           <- bases if frozenBases(baseName)
      (styleName, (name, bold)) <- namedFamily
      result = FontDerivation.styled(AwtFonts.spec(awt), styles.toMap.apply(styleName))
      if (result.family, result.sizePt, result.bold, result.italic, result.ligatures, result.strikethrough) !=
        (name, 14.0f, bold, false, false, false)
    yield s"$baseName / $styleName: $result"
    wrong shouldBe Nil
  }

  it should "keep an installed family and take the style's weight and slant, and a style with no weight is plain, whatever the base was" in {
    val base      = AwtFonts.spec(Font(system, Font.PLAIN, 14))
    val named     = FontDerivation.styled(base, TextStyle(fontFamily = Some(system), isBold = true, isItalic = true))
    val unstyled  = FontDerivation.styled(AwtFonts.spec(Font(system, Font.BOLD, 14)), TextStyle.normal)
    val withStyle = FontDerivation.styled(base, TextStyle.boldItalic)
    List(named, unstyled, withStyle).foreach(_.family shouldBe system)
    List(named, withStyle).foreach(spec => (spec.bold, spec.italic) shouldBe (true, true))
    unstyled.bold shouldBe false
  }

  "A fallback font derived from data" should "be the one frozen from AWT, for every base font, family and ligature setting" in {
    val mismatches = for
      (baseName, awt) <- bases if frozenBases(baseName)
      family          <- fallbackFamilies if !keepsItsName(family)
      ligaturesOn     <- List(false, true)
      expected = frozenView(frozen(s"fallback\t$baseName\t$family / ligatures $ligaturesOn"))
      actual   = seen(FontDerivation.fallback(AwtFonts.spec(awt), family, ligaturesOn))
      if expected != actual
    yield s"$baseName / $family / ligatures $ligaturesOn\n    frozen: $expected\n    data:   $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }

  // Step 5 (#2660): a fallback family keeps its name, where AWT made the families it does not list Dialog. Which
  // families AWT lists depends on the machine, so these are held to the Dialog row with the name put in.
  private def keepsItsName(family: String): Boolean = Set("Noto Color Emoji", "NoSuchFont").contains(family)

  it should "be the Dialog row with the family named, for a family AWT may not list, for every base font" in {
    val mismatches = for
      (baseName, awt) <- bases if frozenBases(baseName)
      family          <- fallbackFamilies if keepsItsName(family)
      ligaturesOn     <- List(false, true)
      dialog   = frozenView(frozen(s"fallback\t$baseName\tDialog / ligatures $ligaturesOn")).split("\t").toList
      expected = (family :: dialog.tail).take(dataColumns).mkString("\t")
      actual = seen(FontDerivation.fallback(AwtFonts.spec(awt), family, ligaturesOn))
        .split("\t")
        .take(dataColumns)
        .mkString("\t")
      if expected != actual
    yield s"$baseName / $family / ligatures $ligaturesOn\n    expected: $expected\n    data:     $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }
