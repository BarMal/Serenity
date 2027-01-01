package com.serenity.perf

import com.serenity.diagnostics.{KeyLatency, LatencySplit, LatencyStage, PhaseStats}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How a typed key's clock readings become the rows the SDL3 key-to-swap benchmark prints (#2380). Every reading is on
  * SDL's clock, in nanoseconds, so a row is a plain difference with no clock to convert.
  */
class SdlKeyToSwapRowsSpec extends AnyFlatSpec with Matchers:

  private def ms(value: Double): Long = (value * 1_000_000.0).toLong

  /** A key SDL stamped at 0, the pump picked up after 1 ms and the swap showed after `shownMs`. */
  private def key(shownMs: Double): KeySwapStamps = KeySwapStamps(event = 0L, pickup = ms(1.0), shown = ms(shownMs))

  "KeySwapRows" should "take key_to_swap from the event's own timestamp to the swap" in {
    val rows = KeySwapRows.of((1 to 20).map(shown => key(shown.toDouble)).toVector)

    rows.keyToSwap.count shouldBe 20
    rows.keyToSwap.p50Ms shouldBe 10.0 +- 1e-9
    rows.keyToSwap.p95Ms shouldBe 19.0 +- 1e-9
  }

  it should "take event_pickup from the event's timestamp to the pump reading it" in {
    val rows = KeySwapRows.of((1 to 20).map(shown => key(shown.toDouble)).toVector)

    rows.eventPickup.p50Ms shouldBe 1.0 +- 1e-9
    rows.eventPickup.p95Ms shouldBe 1.0 +- 1e-9
  }

  it should "report no rows for no keys" in {
    val rows = KeySwapRows.of(Vector.empty)

    rows.keyToSwap.count shouldBe 0
    rows.outOfOrder shouldBe 0
  }

  it should "count a key whose readings are out of order, and say so on the line" in {
    val backwards  = KeySwapStamps(event = ms(5.0), pickup = ms(2.0), shown = ms(9.0))
    val shownEarly = KeySwapStamps(event = 0L, pickup = ms(4.0), shown = ms(3.0))
    val rows       = KeySwapRows.of(Vector(key(8.0), backwards, shownEarly))

    rows.outOfOrder shouldBe 2
    rows.lines("swap_interval=1").head should include("out_of_order=2")
  }

  it should "not mention the order when every key is in order" in {
    KeySwapRows.of(Vector(key(8.0))).lines("swap_interval=1").mkString should not include "out_of_order"
  }

  it should "print one [sdl3-key] line per row, each with its p50 and p95 in milliseconds" in {
    val lines = KeySwapRows.of((1 to 20).map(shown => key(shown.toDouble)).toVector).lines("swap_interval=1")

    lines should contain(
      "[sdl3-key] swap_interval=1 key_to_swap p50=10.00 p95=19.00 max=20.00 n=20"
    )
    lines should contain("[sdl3-key] swap_interval=1 event_pickup p50=1.00 p95=1.00 max=1.00 n=20")
  }

  it should "print the same shape for a row measured elsewhere, such as draw or a stage of the key's wait" in {
    KeySwapRows.line("swap_interval=0", "frame_wait", count = 60, p50Ms = 3.456, p95Ms = 7.0, maxMs = 8.999) shouldBe
      "[sdl3-key] swap_interval=0 frame_wait p50=3.46 p95=7.00 max=9.00 n=60"
  }

  private val someStats = PhaseStats(count = 10, p50Ms = 1.0, p95Ms = 2.0, maxMs = 3.0)

  private def outcome(stages: String*): SdlKeyToSwapBenchmark.Outcome =
    SdlKeyToSwapBenchmark.Outcome(
      swapInterval = 1,
      renderFpsTarget = "60",
      sent = 1,
      arrived = 2,
      keys = Vector(key(8.0)),
      frames = Vector.empty,
      stages = stages.toList.map(_ -> someStats),
      unpainted = 0
    )

  "SdlKeyToSwapBenchmark.Outcome" should "print the trace's stages and the key rows" in {
    val lines = outcome("frame_wait", "apply_decode").lines

    lines.exists(_.contains(" frame_wait p50=")) shouldBe true
    lines.exists(_.contains(" apply_decode p50=")) shouldBe true
    lines.exists(_.contains(" key_to_swap p50=")) shouldBe true
  }

  it should "print the render splits, which say what the frame spent on layout, drawing and the flush" in {
    val lines = outcome("frame_wait", "render", "render_layout", "render_draw", "render_flush", "render_other").lines

    List("render", "render_layout", "render_draw", "render_flush", "render_other").foreach { row =>
      lines.exists(_.contains(s" $row p50=1.00 p95=2.00 max=3.00 n=10")) shouldBe true
    }
  }

  it should "say how many keys were sent, shown and left unpainted, and at what frame rate target" in {
    outcome("frame_wait").lines.head shouldBe
      "[sdl3-key] swap_interval=1 keys sent=1 shown=1 unpainted=0 frames=0 render_fps_target=60"
  }

  it should "say when typed keys never arrived, since the flush key then stands in for one of them" in {
    outcome("frame_wait").copy(keysLost = 1).lines should contain(
      "[sdl3-key] swap_interval=1 keys_lost: 1 typed key(s) never arrived; these rows are not a full run"
    )
    outcome("frame_wait").lines.exists(_.contains("keys_lost")) shouldBe false
  }

  "A window's size" should "be reported when it is not the one the rows were laid out for" in {
    SdlKeyToSwapBenchmark.sizeChange((3000, 2000), (3000, 1946)) shouldBe Some(
      "size_changed: window was 3000x2000px when the run began and is 3000x1946px now; the rows are for neither"
    )
    SdlKeyToSwapBenchmark.sizeChange((3000, 1946), (3000, 1946)) shouldBe None
  }

  "The header notes" should "say the flush key is left out of the rows and what it does to the last key, for either injector" in
    SdlKeyToSwapBenchmark.Injector.values.toList.foreach { injector =>
      val options = SdlKeyToSwapBenchmark.Options.default.copy(injector = injector)
      val notes   = SdlKeyToSwapBenchmark.headerNotes(options).mkString("\n")

      notes should include("flush")
      notes should include("left out of the rows")
      notes should include("last measured key")
      notes should include("hides")
      notes should include("#2818")
    }

  it should "say the pump's wait is not the compositor's hop only for in-process keys" in {
    val inProcess  = SdlKeyToSwapBenchmark.Options.default.copy(injector = SdlKeyToSwapBenchmark.Injector.InProcess)
    val compositor = SdlKeyToSwapBenchmark.Options.default.copy(injector = SdlKeyToSwapBenchmark.Injector.Compositor)

    SdlKeyToSwapBenchmark.headerNotes(inProcess).mkString should include("compositor hop")
    SdlKeyToSwapBenchmark.headerNotes(compositor).mkString should not include "compositor hop"
  }

  it should "say what the render split rows are, so they are not added to render or read as SDL3's cost" in {
    val notes = SdlKeyToSwapBenchmark.headerNotes(SdlKeyToSwapBenchmark.Options.default).mkString("\n")

    notes should include("render_layout")
    notes should include("render_draw")
    notes should include("render_flush")
    notes should include("render_other")
    notes should include("inside render")
    notes should not include "are not reported"
  }

  it should "say the swap is in each key's paint, as in the app, and not in render_other" in {
    val notes = SdlKeyToSwapBenchmark.headerNotes(SdlKeyToSwapBenchmark.Options.default).mkString("\n")

    notes should include("paint_swap")
    notes should not include "waits around the draw"
  }

  "SdlKeyToSwapBenchmark.Outcome" should "say how the startup warm-up ended and on how many frames the caret was shown" in {
    val lines = outcome("frame_wait")
      .copy(startupWarmUp = Some(com.serenity.app.StartupWarmUp.Outcome.Completed(240)), caretFrames = 7)
      .lines

    lines should contain("[sdl3-key] swap_interval=1 startup_warm_up=completed steps=240")
    lines should contain("[sdl3-key] swap_interval=1 caret_frames=7")
  }

  it should "say when the startup warm-up was left out" in {
    outcome("frame_wait").lines should contain("[sdl3-key] swap_interval=1 startup_warm_up=off")
  }

  /** A key whose frame took `renderMs` to render, of which the frame's clock saw `splitsMs` in its phases. */
  private def rendered(seq: Long, renderMs: Double, splitsMs: Map[LatencySplit, Double]): KeyLatency =
    KeyLatency(
      seq,
      whenToEdtMs = 0L,
      stageNanos = LatencyStage.values.toVector.map(stage => if stage == LatencyStage.Render then ms(renderMs) else 0L),
      totalNanos = ms(renderMs),
      splits = splitsMs.view.mapValues(ms).toMap
    )

  private def phases(layout: Double, draw: Double, flush: Double): Map[LatencySplit, Double] =
    Map(LatencySplit.RenderLayout -> layout, LatencySplit.RenderDraw -> draw, LatencySplit.RenderFlush -> flush)

  "render_other" should "be what each key's render took beyond its frame's layout, draw and flush" in {
    val keys = Vector(rendered(1, 10.0, phases(1.0, 5.0, 2.0)), rendered(2, 20.0, phases(2.0, 9.0, 3.0)))

    val (label, stats) = SdlKeyToSwapBenchmark.renderOther(keys).getOrElse(fail("no render_other row"))

    label shouldBe "render_other"
    stats.count shouldBe 2
    stats.maxMs shouldBe 6.0 +- 1e-9
    stats.p50Ms should (be >= 2.0 - 1e-9 and be <= 6.0 + 1e-9)
  }

  it should "not go below zero when the phases were clocked a little longer than the stage" in {
    val (_, stats) =
      SdlKeyToSwapBenchmark.renderOther(Vector(rendered(1, 5.0, phases(1.0, 4.0, 1.0)))).getOrElse(fail("no row"))

    stats.maxMs shouldBe 0.0 +- 1e-9
  }

  it should "not be reported when no key's frame was split, since all of render would then pass for the rest" in {
    SdlKeyToSwapBenchmark.renderOther(Vector(rendered(1, 10.0, Map.empty))) shouldBe None
    SdlKeyToSwapBenchmark.renderOther(Vector.empty) shouldBe None
  }
