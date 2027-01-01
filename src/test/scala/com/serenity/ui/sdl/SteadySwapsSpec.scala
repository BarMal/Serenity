package com.serenity.ui.sdl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SteadySwapsSpec extends AnyFlatSpec with Matchers:

  private val small = Some((240, 160))
  private val large = Some((1920, 1080))

  private def after(frames: (Option[(Int, Int)], Option[(Int, Int)], Option[(Int, Int)])*): SteadySwaps =
    frames.foldLeft(SteadySwaps.none) {
      case (swaps, (surface, window, drawn)) =>
        swaps.asked(surface, window).swapped(drawn)
    }

  private val steadyFrame = (small, small, small)

  "A buffer's age" should "be believed as far back as the window kept its size" in {
    val swaps = after(steadyFrame, steadyFrame).asked(small, small)
    List(0, 1, 2, 3).map(swaps.trusts) shouldBe List(false, true, true, false)
  }

  it should "not be believed before anything was shown" in {
    SteadySwaps.none.asked(small, small).trusts(1) shouldBe false
  }

  it should "not be believed when the window has a size its buffers do not have yet" in {
    after(steadyFrame, steadyFrame).asked(small, large).trusts(1) shouldBe false
  }

  it should "not be believed after a frame during which the buffers changed size" in {
    val swaps = after(steadyFrame, steadyFrame, (small, small, large)).asked(large, large)
    swaps.trusts(1) shouldBe false
  }

  it should "not reach back past a resize once the window is steady again" in {
    val swaps = after(steadyFrame, (small, large, large), (large, large, large)).asked(large, large)
    List(1, 2).map(swaps.trusts) shouldBe List(true, false)
  }

  it should "not be believed when the buffers' size changed without the window having been seen to differ" in {
    after(steadyFrame, steadyFrame).asked(large, large).trusts(1) shouldBe false
  }

  it should "not be believed when a size cannot be told" in {
    after(steadyFrame).asked(None, None).trusts(1) shouldBe false
    after((small, None, small)).asked(small, small).trusts(1) shouldBe false
  }
