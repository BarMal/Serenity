package com.serenity.ui.terminal

import javax.swing.JPanel

import com.serenity.ui.display.DisplayScale
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SwingCanvasGeometryScaleSpec extends AnyFlatSpec with Matchers:

  "SwingCanvasGeometry.deviceScaleOf" should "fall back to One for a canvas with no graphics configuration" in {
    // A panel never added to a shown container has no GraphicsConfiguration.
    val orphan = new JPanel
    orphan.getGraphicsConfiguration shouldBe null

    SwingCanvasGeometry.deviceScaleOf(orphan) shouldBe DisplayScale.One
  }
