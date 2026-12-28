package com.serenity.ui.layout

import java.awt.Font

import com.serenity.testkit.AwtFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Inter subset's specs equal what [[AwtFonts.spec]] reads from the AWT font of the same file, size and style, so a
  * spec that moves to them from `java.awt.Font` measures and draws what it did (#2660).
  */
class BundledInterFontSpec extends AnyFlatSpec with Matchers:

  private val sizes = List(12f, 13f, 14f, 15f)

  "The Inter subset's spec" should "equal the spec read from the AWT font of the subset" in
    sizes.foreach(size => BundledInterFont.spec(size) shouldBe AwtFonts.spec(BundledInterFont.plain(size)))

  it should "equal it with ligatures on" in
    sizes.foreach(size => BundledInterFont.ligaturedSpec(size) shouldBe AwtFonts.spec(BundledInterFont.ligatured(size)))

  it should "equal it slanted" in {
    BundledInterFont.spec(13f).italicised shouldBe AwtFonts.spec(BundledInterFont.plain(13f).deriveFont(Font.ITALIC))
  }
