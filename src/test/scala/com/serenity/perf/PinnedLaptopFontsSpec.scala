package com.serenity.perf

import com.serenity.testkit.TestMeasure
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The specs that count rows and runs are the same on every system only while the text's lines have room to spare. */
class PinnedLaptopFontsSpec extends AnyFlatSpec with Matchers:

  private val prose = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ ".,;:'\"!?-").map(_.toString)

  private def roomPx(font: FontSpec): (Float, Float) =
    val metrics = TestMeasure.cellMetrics(font)
    val ink     = prose.map(TestMeasure.skiaInk(font, _))
    (metrics.ascent + ink.map(_.getTop).min, metrics.lineHeight - metrics.ascent - ink.map(_.getBottom).max)

  "The text of the pinned laptop frames" should "keep a pixel clear of the rows beside it on any system" in {
    val (above, below) = roomPx(PinnedLaptopFonts.text)
    above should be >= 1f
    below should be >= 1f
  }

  "The configuration the frame counts are taken under" should "name only fonts the app ships" in {
    val fonts = FrameCountScenarios.pinnedConfig.editorConfig.fontConfig
    List(fonts.codeFontFamily, fonts.textFontFamily, fonts.uiFontFamily).filterNot(shipped) shouldBe Nil
  }

  private def shipped(family: String): Boolean =
    List("ttf", "otf").exists(kind =>
      Option(getClass.getResource(s"/fonts/${family.replace(" ", "")}-Regular.$kind")).isDefined
    )
