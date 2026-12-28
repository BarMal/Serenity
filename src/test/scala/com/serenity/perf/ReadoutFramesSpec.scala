package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.SkiaFrames
import com.serenity.perf.LaptopFrameBenchmarks.{AlternatingTransition, MaxScrollRowsDrawn, MaxTypingRowsDrawn}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, CursorReadout, Damage}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1b: the readout's frames, drawn onto a persisting image with the damage the app reports, equal frames drawn
  * from scratch -- the readout appearing after a rest, going with the next key, riding a scroll -- and redraw no more
  * rows than the step allows.
  */
class ReadoutFramesSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private lazy val on  = ReadoutFrames.states(on = true)
  private lazy val off = ReadoutFrames.states(on = false)

  private def transition(before: AppState, after: AppState) =
    AlternatingTransition(SkiaFrames, before, after)

  "The readout fixture" should "show the readout after the rest and while scrolling, and not while typing" in {
    CursorReadout.shown(on.rested) shouldBe defined
    CursorReadout.shown(on.afterScroll) shouldBe defined
    List(on.beforeTyping, on.afterTyping).flatMap(CursorReadout.shown) shouldBe empty
  }

  it should "show none at all with the readout off" in {
    List(off.beforeTyping, off.afterTyping, off.rested, off.afterScroll)
      .flatMap(CursorReadout.shown) shouldBe empty
  }

  "The rest" should "damage the frame, so the readout is painted" in {
    DamageProducer.forTransition(on.afterTyping, on.rested) should not be Damage.Nothing
  }

  it should "paint the readout, and the next key take it away, as a frame drawn from scratch does" in
    transition(on.afterTyping, on.rested).verify("rest", ReadoutFrames.MaxRestRowsDrawn)

  "A wheel scroll with the readout shown" should "equal a frame drawn from scratch" in
    transition(on.rested, on.afterScroll).verify("scroll", MaxScrollRowsDrawn)

  "A typing frame with the readout on" should "equal a frame drawn from scratch" in
    transition(on.beforeTyping, on.afterTyping).verify("typing", MaxTypingRowsDrawn)

  private lazy val bottomRow = ReadoutFrames.bottomRowStates

  "A readout with no room after the caret's line" should "be painted low in the pane, on its bottom row" in {
    val (resting, rested) =
      (
        LaptopFrameBenchmarks.rasterColdFrame(bottomRow.afterTyping),
        LaptopFrameBenchmarks.rasterColdFrame(bottomRow.rested)
      )
    val changedYs = LaptopFrameBenchmarks.differingPixels(resting, rested).map(_._2)

    changedYs should not be empty
    changedYs.min should be > resting.heightPx * 3 / 4
  }

  it should "appear after the rest, and go with the next key, as a frame drawn from scratch does" in
    transition(bottomRow.afterTyping, bottomRow.rested).verify("rest", ReadoutFrames.MaxRestRowsDrawn)

  it should "stay on the bottom row through a wheel scroll, as a frame drawn from scratch does" in {
    CursorReadout.shown(bottomRow.afterScroll) shouldBe defined
    transition(bottomRow.rested, bottomRow.afterScroll).verify("scroll", MaxScrollRowsDrawn)
  }

  "The readout rows" should "pair each frame with the readout on and off" in {
    ReadoutFrames.benchmarks.map(_.name) shouldBe List(
      "readout.typing_frame_2x.skia_raster",
      "readout.scroll_frame_2x.skia_raster",
      "readout.rest_frame.prose",
      "readout_off.typing_frame_2x.skia_raster",
      "readout_off.scroll_frame_2x.skia_raster",
      "readout_off.rest_frame.prose"
    )
  }

  they should "each report their allocation, so the on and off sides can be compared by it" in
    ReadoutFrames.benchmarks
      .map(_.name)
      .foreach(name => withClue(name)(BenchmarkRunner.tracksAllocation(name) shouldBe true))
