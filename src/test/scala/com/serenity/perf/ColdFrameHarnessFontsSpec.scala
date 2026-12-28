package com.serenity.perf

import com.serenity.testkit.TestMeasure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The cold-frame specs lay out and draw with fonts the repository ships, so where a paragraph wraps, and so which rows
  * a frame draws, is the same on every machine rather than following whatever a host maps a logical family to.
  */
class ColdFrameHarnessFontsSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private def familyOf(font: com.serenity.ui.renderer.FontSpec): String =
    TestMeasure.faces.faceFor(font).font.getTypeface.getFamilyName

  "The cold-frame harness" should "draw code in the bundled Monaspace Neon" in {
    familyOf(codeFont) shouldBe "Monaspace Neon"
  }

  it should "draw prose and the interface in the bundled Inter subset" in {
    familyOf(textFont) shouldBe "Inter"
    familyOf(uiFont) shouldBe "Inter"
  }
