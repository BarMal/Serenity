package com.serenity.ui.sdl

import com.serenity.ui.sdl.SdlLayouts.HitTest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ChromeRegionsSpec extends AnyFlatSpec with Matchers:

  // A 400 x 300 window with a 30-unit title bar across its top and a close button at its right end.
  private val titleBar = SdlRect(0, 0, 400, 30)
  private val close    = SdlRect(360, 0, 40, 30)
  private val regions =
    ChromeRegions(width = 400, height = 300, draggable = IArray(titleBar), controls = IArray(close), resizeEdge = 5)

  "Chrome regions the window moves itself from" should "answer the application's there, so SDL passes the press on" in {
    val itself = regions.copy(moves = ChromeRegions.MoveBy.Application)
    itself.hitTest(100, 15) shouldBe HitTest.Normal
    itself.hitTest(0, 0) shouldBe HitTest.ResizeTopLeft
    List(regions, itself).foreach { each =>
      each.movesAt(100, 15) shouldBe true
      each.movesAt(370, 15) shouldBe false
      each.movesAt(100, 2) shouldBe false
      each.movesAt(100, 100) shouldBe false
    }
  }

  "Chrome regions" should "resize from each edge and corner of the window" in {
    val cases = List(
      (0, 0)     -> HitTest.ResizeTopLeft,
      (200, 0)   -> HitTest.ResizeTop,
      (399, 0)   -> HitTest.ResizeTopRight,
      (399, 150) -> HitTest.ResizeRight,
      (399, 299) -> HitTest.ResizeBottomRight,
      (200, 299) -> HitTest.ResizeBottom,
      (0, 299)   -> HitTest.ResizeBottomLeft,
      (0, 150)   -> HitTest.ResizeLeft
    )
    cases.foreach { case ((x, y), expected) => withClue(s"($x, $y)")(regions.hitTest(x, y) shouldBe expected) }
  }

  it should "resize only within the edge's width" in {
    regions.hitTest(4, 150) shouldBe HitTest.ResizeLeft
    regions.hitTest(5, 150) shouldBe HitTest.Normal
    regions.hitTest(200, 295) shouldBe HitTest.ResizeBottom
    regions.hitTest(200, 294) shouldBe HitTest.Normal
  }

  it should "move the window from the title bar, but leave its controls to the application" in {
    regions.hitTest(100, 15) shouldBe HitTest.Draggable
    regions.hitTest(370, 15) shouldBe HitTest.Normal
    regions.hitTest(359, 15) shouldBe HitTest.Draggable
  }

  it should "leave the rest of the window to the application" in {
    regions.hitTest(200, 150) shouldBe HitTest.Normal
    regions.hitTest(200, 30) shouldBe HitTest.Normal
  }

  it should "not resize a window that cannot be resized now, such as a maximised one" in {
    val maximised = regions.copy(resizeEdge = 0)
    maximised.hitTest(0, 0) shouldBe HitTest.Draggable
    maximised.hitTest(0, 150) shouldBe HitTest.Normal
    maximised.hitTest(399, 15) shouldBe HitTest.Normal
  }

  it should "call every point the application's when there is no chrome" in
    List((0, 0), (200, 15), (399, 299), (-1, -1), (500, 500)).foreach { (x, y) =>
      ChromeRegions.None.hitTest(x, y) shouldBe HitTest.Normal
    }

  it should "call a point outside the window the application's" in {
    regions.hitTest(-1, 150) shouldBe HitTest.Normal
    regions.hitTest(400, 150) shouldBe HitTest.Normal
    regions.hitTest(200, 300) shouldBe HitTest.Normal
  }
