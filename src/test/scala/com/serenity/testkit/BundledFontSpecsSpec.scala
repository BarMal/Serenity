package com.serenity.testkit

import java.awt.Font

import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Each bundled file's spec equals what [[AwtFonts.spec]] reads from the AWT font of that file at the same size, so a
  * spec that moves to it from a font the test read from the file measures and draws what it did (#2660).
  */
class BundledFontSpecsSpec extends AnyFlatSpec with Matchers:

  private def awtRead(resource: String, size: Float): Font =
    val stream = getClass.getResourceAsStream(resource)
    try Font.createFont(Font.TRUETYPE_FONT, stream).deriveFont(size)
    finally stream.close()

  private val files: List[(String, Float => FontSpec)] = List(
    "/fonts/CourierPrime-Regular.ttf"  -> BundledFontSpecs.courierPrime,
    "/fonts/CourierPrime-Bold.ttf"     -> BundledFontSpecs.courierPrimeBold,
    "/fonts/MonaspaceNeon-Regular.otf" -> BundledFontSpecs.monaspaceNeon,
    "/fonts/Inter-Regular-Subset.ttf"  -> BundledFontSpecs.interSubset,
    "/fonts/NotoSans-Regular.ttf"      -> BundledFontSpecs.notoSans,
    "/fonts/SerenityFallbackTest.ttf"  -> BundledFontSpecs.fallbackTest,
    "/fonts/SerenityProseTest.ttf"     -> BundledFontSpecs.proseTest
  )

  "Every bundled file's spec" should "equal the spec read from the AWT font of the file" in {
    val wrong = for
      (resource, spec) <- files
      size             <- List(10f, 12f, 14f)
      read = AwtFonts.spec(awtRead(resource, size))
      if spec(size) != read
    yield s"$resource at $size: data ${spec(size)}, AWT $read"
    withClue(wrong.mkString("\n", "\n", "\n"))(wrong shouldBe Nil)
  }
