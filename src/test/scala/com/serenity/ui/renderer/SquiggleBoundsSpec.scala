package com.serenity.ui.renderer

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A squiggle's bounds, worked out from its start, width, top, amplitude and clip without making its segments: the Skia
  * surface books and draws it as that box, on every misspelling of every frame, where building and folding the segments
  * allocated more than the drawing did (#2884).
  */
class SquiggleBoundsSpec extends AnyFlatSpec with Matchers:

  /** The box the segments themselves span, the reference. */
  private def boundsOfSegments(
    startXPx: Int,
    widthPx: Int,
    topPx: Int,
    amplitude: Int,
    clipBottomPx: Int
  ): Option[PixelRect] =
    val rects = RendererHighlights.squiggleRects(startXPx, widthPx, topPx, amplitude, clipBottomPx)
    Option.when(rects.nonEmpty) {
      val quads  = rects.grouped(4).toList
      val left   = quads.map(_(0)).min
      val top    = quads.map(_(1)).min
      val right  = quads.map(q => q(0) + q(2)).max
      val bottom = quads.map(q => q(1) + q(3)).max
      PixelRect(left, top, right - left, bottom - top)
    }

  "A squiggle's bounds" should "be the box its segments span, at every width, start, amplitude and clip" in {
    for
      amplitude <- 1 to 3
      widthPx   <- 0 to 41
      startXPx  <- Seq(0, 3, 4)
      clipDepth <- -1 to amplitude + 2
    do
      val topPx = 20
      withClue(s"width $widthPx, start $startXPx, amplitude $amplitude, clip at top + $clipDepth: ") {
        RendererHighlights.squiggleBounds(startXPx, widthPx, topPx, amplitude, topPx + clipDepth) shouldBe
          boundsOfSegments(startXPx, widthPx, topPx, amplitude, topPx + clipDepth)
      }
  }

  it should "be nothing when the clip leaves no segment" in {
    RendererHighlights.squiggleBounds(3, 30, 20, 2, 20) shouldBe None
    RendererHighlights.squiggleBounds(3, 30, 20, 2, 5) shouldBe None
  }
