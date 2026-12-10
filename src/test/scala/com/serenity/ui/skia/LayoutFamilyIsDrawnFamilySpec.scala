package com.serenity.ui.skia

import com.serenity.ui.fonts.{FontDerivation, LogicalFontFamilies}
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Layout measures a logical family in the family it resolves to, and Skia draws it with a typeface it chooses itself;
  * the two must be the same family, or measured is not drawn. Both read the one resolver, so a change that gives either
  * side a source of its own fails here.
  */
class LayoutFamilyIsDrawnFamilySpec extends AnyFlatSpec with Matchers:

  private val base =
    FontSpec("Inter", "Inter", 12f, bold = false, italic = false, ligatures = false, strikethrough = false)

  private def onLinuxWithFontconfig(): Unit =
    assume(System.getProperty("os.name", "").toLowerCase.contains("linux"), "logical families resolve on Linux only")
    assume(
      scala.util.Try(new ProcessBuilder("fc-match", "--version").start().waitFor() == 0).getOrElse(false),
      "fc-match is not available"
    )

  LogicalFontFamilies.Logical.toList.sorted.foreach { logical =>
    s"The family layout measures $logical in" should "be the family Skia draws it with" in {
      onLinuxWithFontconfig()
      val measured = FontDerivation.styled(base, TextStyle(fontFamily = Some(logical))).family
      withClue(s"$logical did not resolve; ")(measured should not be logical)
      val drawn = new SkiaFontCache().faceFor(base.copy(family = logical, faceName = logical)).font.getTypeface
      withClue(s"$logical: layout measures '$measured', Skia draws '${drawn.getFamilyName}'; ")(
        drawn.getFamilyName.toLowerCase shouldBe measured.toLowerCase
      )
    }
  }
