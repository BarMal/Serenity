package com.serenity.ui.skia

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Each line `TextLine` shapes opens its fallback font's file for itself, and Skia's glyph cache keeps that font open
  * once the line is closed, for up to 2048 lines unless told otherwise (#3426).
  */
class OpenFontFilesSpec extends AnyFlatSpec with Matchers:

  /** The 256 fonts the glyph cache may hold and the 100 or so HarfBuzz does, against a thousand lines and more. */
  private val Most = 450L

  "The font files left open" should "be far fewer than the lines compared by the agreement check, or shaped and closed" in {
    val measured = OpenFontFilesChild.measured.fold(fail(_), identity)
    assume(measured.isDefined, "only Linux lists a process's mapped files, and an ideograph needs a font")
    measured.foreach { (afterCheck, afterLines) =>
      info(s"$afterCheck after the check, $afterLines after the lines")
      afterCheck should be < Most
      afterLines should be < Most
    }
  }
