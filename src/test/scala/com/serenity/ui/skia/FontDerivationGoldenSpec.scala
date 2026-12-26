package com.serenity.ui.skia

import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontDerivation, FontLoader, LogicalFontFamilies}
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a style or a fallback family derives from a base font, held to a golden: the fields a spec carries and the Skia
  * font each draws equal the rows of `derivation/expected-fonts.tsv` over every base font and style below. The rows
  * were frozen from AWT's derivation before it was replaced (#2660 step 3) and are now the derivation's own golden.
  * Only what does not depend on the machine's fonts is frozen: a row whose family the machine resolves (a style naming
  * a logical family, the colour-emoji fallback, a base named after an installed font) is held to the rule the
  * derivation follows instead, and the Skia draw columns are frozen only for the bundled families, whose faces ship
  * with the app; for any other family, which face Skia finds and whether it must embolden or skew depends on what is
  * installed.
  */
class FontDerivationGoldenSpec extends AnyFlatSpec with Matchers:

  locally(FontDerivation.fallback(FontLoader.logicalSpec("Dialog", 12f), "Dialog"))

  // An installed family for the "system" bases, chosen the same way on every host: the first, in sorted order, of the
  // DejaVu Sans families Skia lists that is not a monospaced one, else the name itself.
  private val system =
    val fonts = org.jetbrains.skia.FontMgr.Companion.getDefault()
    (0 until fonts.getFamiliesCount)
      .map(fonts.getFamilyName)
      .sorted
      .find(name => name.startsWith("DejaVu Sans") && !name.contains("Mono"))
      .getOrElse("DejaVu Sans")

  private val bases: List[(String, FontSpec)] = List(
    "bundled-code, ligatures" -> FontLoader.previewCodeSpec(FontConfig(fontSize = 14f, enableLigatures = true)),
    "bundled-code"            -> FontLoader.previewCodeSpec(FontConfig(fontSize = 14f, enableLigatures = false)),
    "courier-prime"           -> FontLoader.logicalSpec("Courier Prime", 14f),
    "Monospaced"              -> FontLoader.logicalSpec("Monospaced", 14f),
    "SansSerif"               -> FontLoader.logicalSpec("SansSerif", 14f),
    "Serif"                   -> FontLoader.logicalSpec("Serif", 14f),
    "Dialog"                  -> FontLoader.logicalSpec("Dialog", 14f),
    "system"                  -> FontLoader.logicalSpec(system, 14f),
    "system bold"             -> FontLoader.logicalSpec(system, 14f).copy(bold = true)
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

  "A styled font derived from data" should "be the golden row, for every base font and style" in {
    val mismatches = for
      (baseName, base)   <- bases if frozenBases(baseName)
      (styleName, style) <- styles if !style.fontFamily.contains(system) && !machineResolved(styleName) &&
        !namedFamily.contains(styleName)
      expected = frozenView(frozen(s"styled\t$baseName\t$styleName"))
      actual   = seen(FontDerivation.styled(base, style))
      if expected != actual
    yield s"$baseName / $styleName\n    frozen: $expected\n    data:   $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }

  it should "name the family a style asks for as the machine resolves it" in {
    val styled = List(
      (TextStyle(fontFamily = Some("Monospaced")), false, false),
      (TextStyle(fontFamily = Some("monospaced")), false, false),
      (TextStyle(fontFamily = Some("SansSerif"), isBold = true), true, false),
      (TextStyle(fontFamily = Some("Serif"), isItalic = true), false, true)
    )
    val wrong = for
      (_, base)             <- bases
      (style, bold, italic) <- styled
      result = FontDerivation.styled(base, style)
      expected = (
        LogicalFontFamilies.system.resolve(style.fontFamily.getOrElse("")),
        14.0f,
        bold,
        italic,
        false,
        false
      )
      if (result.family, result.sizePt, result.bold, result.italic, result.ligatures, result.strikethrough) != expected
    yield s"$style over ${base.family}: $result"
    wrong shouldBe Nil
  }

  it should "keep the family a style names, whichever base it is over" in {
    val wrong = for
      (baseName, base)          <- bases if frozenBases(baseName)
      (styleName, (name, bold)) <- namedFamily
      result = FontDerivation.styled(base, styles.toMap.apply(styleName))
      if (result.family, result.sizePt, result.bold, result.italic, result.ligatures, result.strikethrough) !=
        (name, 14.0f, bold, false, false, false)
    yield s"$baseName / $styleName: $result"
    wrong shouldBe Nil
  }

  it should "keep an installed family and take the style's weight and slant, and a style with no weight is plain, whatever the base was" in {
    val base      = FontLoader.logicalSpec(system, 14f)
    val named     = FontDerivation.styled(base, TextStyle(fontFamily = Some(system), isBold = true, isItalic = true))
    val unstyled  = FontDerivation.styled(base.copy(bold = true), TextStyle.normal)
    val withStyle = FontDerivation.styled(base, TextStyle.boldItalic)
    List(named, unstyled, withStyle).foreach(_.family shouldBe system)
    List(named, withStyle).foreach(spec => (spec.bold, spec.italic) shouldBe (true, true))
    unstyled.bold shouldBe false
  }

  "A fallback font derived from data" should "be the golden row, for every base font, family and ligature setting" in {
    val mismatches = for
      (baseName, base) <- bases if frozenBases(baseName)
      family           <- fallbackFamilies if !keepsItsName(family)
      ligaturesOn      <- List(false, true)
      expected = frozenView(frozen(s"fallback\t$baseName\t$family / ligatures $ligaturesOn"))
      actual   = seen(FontDerivation.fallback(base, family, ligaturesOn))
      if expected != actual
    yield s"$baseName / $family / ligatures $ligaturesOn\n    frozen: $expected\n    data:   $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }

  // Step 5 (#2660): a fallback family keeps its name, where AWT made the families it does not list Dialog. Which
  // families AWT lists depends on the machine, so these are held to the Dialog row with the name put in.
  private def keepsItsName(family: String): Boolean = Set("Noto Color Emoji", "NoSuchFont").contains(family)

  it should "be the Dialog row with the family named, for a family that keeps its name, for every base font" in {
    val mismatches = for
      (baseName, base) <- bases if frozenBases(baseName)
      family           <- fallbackFamilies if keepsItsName(family)
      ligaturesOn      <- List(false, true)
      dialog   = frozenView(frozen(s"fallback\t$baseName\tDialog / ligatures $ligaturesOn")).split("\t").toList
      expected = (family :: dialog.tail).take(dataColumns).mkString("\t")
      actual = seen(FontDerivation.fallback(base, family, ligaturesOn))
        .split("\t")
        .take(dataColumns)
        .mkString("\t")
      if expected != actual
    yield s"$baseName / $family / ligatures $ligaturesOn\n    expected: $expected\n    data:     $actual"
    withClue(s"${mismatches.size} differ:\n${mismatches.mkString("\n")}\n")(mismatches shouldBe Nil)
  }

  "A base font in a family no host has" should "keep its family through every style that names none, and a fallback name the fallback family" in {
    val base = FontLoader.logicalSpec("NoSuchFont", 14f)
    val styledFamilies =
      styles
        .filter((_, style) => style.fontFamily.isEmpty)
        .map((name, style) => name -> FontDerivation.styled(base, style).family)
    val fallbackFamilies = List(false, true).map(on => FontDerivation.fallback(base, "Dialog", on).family)
    styledFamilies.filterNot(_._2 == "NoSuchFont") shouldBe Nil
    fallbackFamilies.distinct shouldBe List("Dialog")
  }
