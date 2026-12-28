package com.serenity.ui.skia

import com.serenity.testkit.TestFontSpecs
import org.jetbrains.skia.{Font, Graphics, Paint, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Skia keeps the drawn shape of every glyph it has rasterised up to a limit for the whole process, 2 MB unless told
  * otherwise, which the characters of one Chinese document overflow at 2x.
  */
class GlyphMaskRoomSpec extends AnyFlatSpec with Matchers:

  private val SkiaDefault = 2 * 1024 * 1024

  "The drawn glyphs of a Chinese document" should "all be kept, once the app's fonts are made" in {
    val _ = new SkiaFontCache().faceFor(TestFontSpecs.logical("SansSerif", 14f))
    val typeface =
      FallbackFonts.system.typefaceFor(SkiaTypefaces.fontFor(TestFontSpecs.logical("Serif", 14f)).getTypeface, 0x4e00)
    assume(typeface.isDefined, "no installed font has ideographs")

    typeface.foreach { face =>
      val font    = new Font(face, 40f)
      val surface = Surface.Companion.makeRasterN32Premul(1200, 60)
      val paint   = new Paint()
      try
        (0x4e00 until 0x4e00 + 3000).grouped(30).foreach { characters =>
          surface.getCanvas.drawString(characters.map(Character.toString).mkString, 0f, 45f, font, paint)
        }
        Graphics.Companion.getFontCacheUsed should be > SkiaDefault
      finally
        paint.close()
        surface.close()
        font.close()
    }
  }
