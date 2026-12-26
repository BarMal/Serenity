package com.serenity.perf

import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.layout.BundledInterFont
import com.serenity.ui.skia.SkiaTextCaches
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class FrameCountPinnedFontSpec extends AnyFlatSpec with Matchers:

  // The family the bundled subset's own name table gives (name ID 1), so neither test reads it back through Skia.
  private val bundledInterFamily = Some("Inter")

  "The frame-count scenarios' Skia caches" should "draw the pinned Inter from the bundled subset, whatever the machine has installed" in {
    FrameCountScenarios.pinnedInterFamily.toOption shouldBe bundledInterFamily
  }

  it should "give Skia that family for the AWT font the scenarios lay out with" in {
    val owner = TestMeasure.renderCaches()
    val _     = FrameCountScenarios.pinnedInterCaches(owner)

    Some(
      SkiaTextCaches
        .of(owner.backendCaches)
        .fonts
        .faceFor(AwtFonts.spec(BundledInterFont.plain(14f)))
        .font
        .getTypeface
        .getFamilyName
    ) shouldBe bundledInterFamily
  }
