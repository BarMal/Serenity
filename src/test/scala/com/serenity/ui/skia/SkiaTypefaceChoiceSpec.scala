package com.serenity.ui.skia

import com.serenity.testkit.TestFontSpecs
import com.serenity.ui.fonts.{BundledFamily, LogicalFontFamilies}
import com.serenity.ui.renderer.FontSpec
import org.jetbrains.skia.{Font as SkFont, FontMgr, FontStyleSet, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The face a family's font is drawn in is the one Skia's own style matching picks for the weight and slant asked for:
  * an independent oracle, not what any other font stack reports. Only real families are compared: the set a logical
  * alias such as `Serif` names mixes families, which Skia's matching ranks across. A family the application bundles is
  * drawn from the bundle instead, even where the machine has its own copy (#2788).
  */
class SkiaTypefaceChoiceSpec extends AnyFlatSpec with Matchers:

  private val Width5 = 5 << 16
  private val Italic = 1 << 24

  private def skiaMatch(set: FontStyleSet, weight: Int, slant: Int): Typeface =
    val matchStyle = classOf[FontStyleSet].getMethods.find(_.getName.startsWith("matchStyle-"))
    matchStyle.fold(fail("Skiko has no FontStyleSet.matchStyle"))(
      _.invoke(set, Integer.valueOf(weight | Width5 | slant)).asInstanceOf[Typeface]
    )

  /** Skia hands out a new typeface object for each match, so two are the same face when they read the same. */
  private def describe(face: Typeface): (String, Int, Boolean, Float) =
    (
      face.getFamilyName,
      SkiaFontWeight.of(face),
      face.isItalic,
      new SkFont(face, 14f).measureTextWidth("Hamburgefonstiv")
    )

  private val families =
    List("Inter", "DejaVu Sans", "DejaVu Serif", "DejaVu Sans Mono", "Liberation Serif")

  for
    family                <- families;
    (label, bold, italic) <- List(("plain", false, false), ("bold", true, false), ("italic", false, true))
  do
    s"A $label $family font" should "be drawn in the face Skia's own style matching picks, where the system has the family" in {
      val set = FontMgr.Companion.getDefault().matchFamily(family)
      assume(set != null && set.count() > 0, s"$family is not a family of this machine's font manager")
      assume(
        !italic || (0 until set.count()).exists(index => Option(set.getTypeface(index)).exists(_.isItalic)),
        s"$family lists no italic face, so it is drawn upright and skewed, where fontconfig would substitute one"
      )
      val spec   = FontSpec(family, family, 14f, bold, italic, ligatures = false, strikethrough = false)
      val chosen = SkiaTypefaces.fontFor(spec).getTypeface
      val oracle = skiaMatch(set, if bold then 700 else 400, if italic then Italic else 0)
      withClue(s"chosen ${describe(chosen)}, Skia matches ${describe(oracle)}: ")(
        describe(chosen) shouldBe describe(oracle)
      )
    }

  /** The `head` table, whose checksum covers the whole file: another release of a family has the same names and may
    * measure the same.
    */
  private def fileOf(face: Typeface): List[Byte] =
    Option(face.getTableData("head"))
      .map(_.getBytes.toList)
      .getOrElse(fail(s"${face.getFamilyName} has no head table"))

  for
    family <- BundledFamily.all
    (style, bold, italic) <- List(
      ("Regular", false, false),
      ("Bold", true, false),
      ("Italic", false, true),
      ("BoldItalic", true, true)
    )
  do
    s"A $style ${family.name} font" should "be drawn in the bundled file, whatever copy the system has" in {
      val resource = s"/fonts/${family.filePrefix}-$style.ttf"
      val bundled  = TestBundledTypefaces.load(resource).getOrElse(fail(s"$resource is not on the classpath"))
      val spec     = FontSpec(family.name, family.name, 14f, bold, italic, ligatures = false, strikethrough = false)
      val chosen   = SkiaTypefaces.fontFor(spec).getTypeface
      withClue(s"chosen ${describe(chosen)}, bundled ${describe(bundled)}: ") {
        describe(chosen) shouldBe describe(bundled)
        fileOf(chosen) shouldBe fileOf(bundled)
      }
    }

  for
    logical <- List(
      LogicalFontFamilies.SansSerif,
      LogicalFontFamilies.Dialog,
      LogicalFontFamilies.Serif,
      LogicalFontFamilies.Monospaced,
      LogicalFontFamilies.DialogInput
    );
    (label, bold) <- List(("plain", false), ("bold", true))
  do
    s"A $label $logical font" should "be drawn in the family layout resolves the logical name to" in {
      val resolved = LogicalFontFamilies.system.resolve(logical)
      assume(resolved != logical, s"this machine's fontconfig names no installed family for $logical")
      val spec   = TestFontSpecs.logical(logical, 14, bold)
      val chosen = SkiaTypefaces.fontFor(spec).getTypeface.getFamilyName
      chosen shouldBe resolved
    }

  "A bundled family the system does not have" should "be drawn in its bundled face, not in what the font manager answers an unknown name with" in {
    val named = TestBundledTypefaces.load("/fonts/MonaspaceNeon-Regular.otf").map(_.getFamilyName)
    assume(named.isDefined, "the bundled Monaspace Neon is not on the classpath")
    assume(
      named.exists(name =>
        Option(FontMgr.Companion.getDefault().matchFamily(name)).forall(set => !listsFamily(set, name))
      ),
      "this machine has Monaspace Neon installed"
    )
    val chosen =
      named.map(family =>
        SkiaTypefaces.fontFor(FontSpec(family, family, 14.0f, false, false, false, false)).getTypeface.getFamilyName
      )
    chosen.map(_.toLowerCase) should contain("monaspace neon")
  }

  private def listsFamily(set: FontStyleSet, family: String): Boolean =
    (0 until set.count()).exists(index =>
      Option(set.getTypeface(index)).exists(_.getFamilyName.equalsIgnoreCase(family))
    )
