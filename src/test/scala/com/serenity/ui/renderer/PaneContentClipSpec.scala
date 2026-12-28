package com.serenity.ui.renderer

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PaneContentClipSpec extends AnyFlatSpec with Matchers:

  "Painting rows of a pane" should "reach below the last one only from within a line of it" in {
    PaneContentClip.reachesBelowRows(30, Some(Set(4, 27))) shouldBe false
    PaneContentClip.reachesBelowRows(30, Some(Set(4, 28))) shouldBe true
    PaneContentClip.reachesBelowRows(30, Some(Set(29))) shouldBe true
    PaneContentClip.reachesBelowRows(30, Some(Set.empty)) shouldBe false
  }

  it should "reach below it when every row is painted" in {
    PaneContentClip.reachesBelowRows(30, None) shouldBe true
  }
