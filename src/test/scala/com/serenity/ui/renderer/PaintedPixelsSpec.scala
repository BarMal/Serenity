package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PaintedPixelsSpec extends AnyFlatSpec with Matchers:

  private val paper = RenderColor.fromArgb(0xff101010)
  private val ink   = RenderColor.fromArgb(0xfff0f0f0)

  private def cleared(areas: PixelRect*): PaintedPixels =
    val painted = PaintedPixels(TouchedPixels.Spare())
    painted.cleared(paper, areas.toList, clipped = false)
    painted

  /** The pixel rows filled for a run over the area, none when it needs no fill. */
  extension (painted: PaintedPixels)

    private def filled(left: Int, top: Int, right: Int, bottom: Int, background: RenderColor): Option[(Int, Int)] =
      val rows = AtomicReference(Option.empty[(Int, Int)])
      painted.fillUnclean(left, top, right, bottom, background)((l, from, r, until) =>
        withClue("across the run: ")((l, r) shouldBe (left, right))
        rows.set(Some((from, until)))
      ) shouldBe rows.get.isDefined
      rows.get

  private def frame = cleared(PixelRect(0, 0, 200, 100))

  "A run on its own colour" should "need no fill where nothing was painted since the clear" in {
    frame.filled(10, 20, 150, 40, paper) shouldBe None
    frame.filled(10, 20, 150, 40, ink) shouldBe Some((20, 40))
  }

  it should "need none between things painted on every side of it, as a row beside its gutter and under another's marks" in {
    val painted = frame
    painted.touched(0, 0, 10, 100)
    painted.touched(150, 0, 50, 100)
    painted.touched(0, 0, 200, 20)
    painted.touched(0, 40, 200, 60)
    painted.filled(10, 20, 150, 40, paper) shouldBe None
  }

  it should "need the pixel rows filled where a single pixel was painted, wherever that lies, and no others" in
    List((10, 20), (149, 39), (63, 30), (64, 30), (127, 30), (128, 30)).foreach { (x, y) =>
      val painted = frame
      painted.touched(x, y, 1, 1)
      withClue(s"$x,$y: ")(painted.filled(10, 20, 150, 40, paper) shouldBe Some((y, y + 1)))
    }

  it should "need none again after the next clear" in {
    val painted = frame
    painted.touched(0, 0, 200, 100)
    painted.cleared(paper, List(PixelRect(0, 0, 200, 100)), clipped = false)
    painted.filled(10, 20, 150, 40, paper) shouldBe None
  }

  it should "need one outside what was cleared" in {
    val painted = cleared(PixelRect(0, 20, 200, 20))
    painted.filled(0, 20, 200, 40, paper) shouldBe None
    painted.filled(0, 20, 200, 41, paper) shouldBe Some((20, 41))
    painted.touched(0, 60, 300, 300)
    painted.filled(0, 20, 200, 40, paper) shouldBe None
  }

  "A finished frame" should "leave its map to the next, which starts clean" in {
    val spare  = TouchedPixels.Spare()
    val bounds = List(PixelRect(0, 0, 200, 100))
    val first  = PaintedPixels(spare)
    first.cleared(paper, bounds, clipped = false)
    first.touched(0, 0, 200, 100)
    first.release()
    first.filled(10, 20, 150, 40, paper) shouldBe Some((20, 40))

    spare.isEmpty shouldBe false
    val second = PaintedPixels(spare)
    second.cleared(paper, bounds, clipped = false)
    spare.isEmpty shouldBe true
    second.filled(10, 20, 150, 40, paper) shouldBe None
  }

  "Two frames drawn at once" should "each keep what was painted on them" in {
    val spare          = TouchedPixels.Spare()
    val (outer, inner) = (PaintedPixels(spare), PaintedPixels(spare))
    List(outer, inner).foreach(_.cleared(paper, List(PixelRect(0, 0, 200, 100)), clipped = false))
    outer.touched(0, 30, 10, 1)
    inner.release()
    outer.filled(0, 20, 150, 40, paper) shouldBe Some((30, 31))
  }

  "A strip cleared again" should "be as after a clear for what is painted into it, however much was painted there" in {
    val painted = cleared(PixelRect(0, 60, 200, 20))
    painted.touched(0, 40, 200, 2)
    painted.repainting(paper, PixelRect(0, 40, 200, 2)) {
      painted.filled(0, 24, 200, 41, paper) shouldBe None
      painted.filled(0, 41, 200, 58, paper) shouldBe None
      painted.touched(20, 41, 1, 1)
      painted.filled(0, 41, 200, 58, paper) shouldBe Some((41, 42))
    }
    painted.filled(0, 40, 200, 42, paper) shouldBe Some((40, 42))
    painted.filled(0, 60, 200, 80, paper) shouldBe None
  }
