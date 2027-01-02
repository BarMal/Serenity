package com.serenity.perf

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The extension is part of `runBenchmark` only when a session is handed in, and never for a benchmark whose calls grow
  * the state it measures.
  */
class BenchmarkRunnerWarmupSpec extends AnyFlatSpec with Matchers:

  private val quick = WarmupExtension.Settings.default.copy(
    roundNanos = 1_000_000L,
    windowRounds = 10,
    runCapNanos = Some(2_000_000_000L),
    rowCapNanos = 300_000_000L
  )

  private def benchmark(name: String, fixedSampleCount: Boolean, calls: java.util.concurrent.atomic.AtomicInteger) =
    BenchmarkRunner.Benchmark(name, 2, 3, () => (), () => calls.incrementAndGet(), fixedSampleCount = fixedSampleCount)

  "runBenchmark" should "spend warm-up budget on an ordinary benchmark" in {
    val session = WarmupExtension.Session.sized(quick, rows = 1)
    val _ =
      BenchmarkRunner.runBenchmark(benchmark("ordinary", false, new java.util.concurrent.atomic.AtomicInteger), session)
    session.budget.spentNanos should be > 0L
  }

  it should "leave a benchmark that grows its own state alone, so its p50 does not drift with the extra calls" in {
    val session = WarmupExtension.Session.sized(quick, rows = 1)
    val _ =
      BenchmarkRunner.runBenchmark(benchmark("grows", true, new java.util.concurrent.atomic.AtomicInteger), session)
    session.budget.spentNanos shouldBe 0L
  }

  it should "do nothing extra when the session is off" in {
    val session = WarmupExtension.Session.off
    val _ =
      BenchmarkRunner.runBenchmark(benchmark("ordinary", false, new java.util.concurrent.atomic.AtomicInteger), session)
    session.budget.spentNanos shouldBe 0L
  }

  /** Which calls, counted from the first, a row's samples covered: what it timed, when each call grows its text. */
  private def timedCalls(callNanos: Long): List[Int] =
    val calls = new java.util.concurrent.atomic.AtomicInteger
    val row = BenchmarkRunner.Benchmark(
      "laptop.test.grows",
      2,
      3,
      () => (),
      () =>
        val started = System.nanoTime()
        val _       = Iterator.continually(System.nanoTime()).find(_ - started >= callNanos)
        calls.incrementAndGet()
      ,
      growing = Some(BenchmarkRunner.Growing(warmups = 10, batch = 2))
    )
    val result = BenchmarkRunner.runBenchmark(row, WarmupExtension.Session.sized(quick, rows = 1))
    List(result.warmupInvocations, result.batch, result.iterations, calls.get)

  "A benchmark whose calls grow what it measures" should "time the same calls however fast they are" in {
    val slow = timedCalls(callNanos = 3_000_000L)
    val fast = timedCalls(callNanos = 0L)

    slow shouldBe fast
    // Ten to warm up, three samples of two to time, and three of two more to count what they allocate.
    fast shouldBe List(10, 2, 3, 22)
  }

  /** Rows named after an edit that leave the text as they found it: they undo what they type, or draw two fixed states
    * in turn.
    */
  private val leavesTextAsItWas = Set(
    "command_runner.palette.keystroke",
    "command_runner.settings.keystroke",
    "find_replace.large_query_keystroke",
    "laptop.damage.typing_transition",
    "laptop.input.state_manager.type_and_delete",
    "laptop.input.state_manager.typewriter_keystroke",
    "laptop.render.line_number_divider_hairline.typing_frame_2x.skia_raster",
    "laptop.render.line_number_divider_none.typing_frame_2x.skia_raster",
    "laptop.render.line_number_divider_stripe.typing_frame_2x.skia_raster",
    "laptop.render.minimal_panel_floating.typing_frame_2x.skia_raster",
    "laptop.render.minimal_panel_flush.typing_frame_2x.skia_raster",
    "laptop.render.pinned_panel.typing_frame_2x.skia_raster",
    "laptop.render.typing_frame_2x.chapter_ghosts.skia_raster",
    "laptop.render.typing_frame_2x.diagnostics_gutter_cells.skia_raster",
    "laptop.render.typing_frame_2x.diagnostics_gutter_measured.skia_raster",
    "laptop.render.typing_frame_2x.ereader_railed.skia_raster",
    "laptop.render.typing_frame_2x.ereader_railed_fresh_text.skia_raster",
    "laptop.render.typing_frame_2x.ereader_railed_ghosts.skia_raster",
    "laptop.render.typing_frame_2x.spell_marks_every_word.skia_raster",
    "laptop.render.typing_frame_floating_2x.skia_raster",
    "novel.outline.after_edit",
    "novel.typing.mid_chapter.plain_row",
    "novel.typing.mid_chapter.typographic_row",
    "novel.typing_frame_2x.mid_chapter_page.skia_raster",
    "outline.section_words.after_edit.novel_120k",
    "panes.split1.typing_frame.skia_raster",
    "panes.split2.typing_frame.skia_raster",
    "panes.split4.typing_frame.skia_raster",
    "readout.typing_frame_2x.skia_raster",
    "readout_off.typing_frame_2x.skia_raster",
    "skia.compare.skia_raster.bundled_ligature_font.typing_frame_2x",
    "skia.compare.skia_raster.system_monospace.typing_frame_2x",
    "skia.laptop.render.typing_frame_2x",
    "tui.flush.typing_frame.200x60",
    "tui.frame.typing.200x60"
  )

  "Every row named after an edit" should "say that it grows its text, start each call afresh, or be known to leave it as it was" in {
    val edits = PerformanceBenchmarks
      .declared(row => row.name -> (row.growing.isDefined || row.freshFixture.isDefined))
      .filter((name, _) =>
        List("typing", "type_", "keystroke", "two_runtimes", "_enter", "after_edit").exists(name.contains)
      )

    edits.collect { case (name, false) => name }.toSet shouldBe leavesTextAsItWas
  }

  "runMatching" should "not extend anything unless it is given a session" in {
    val calls = new java.util.concurrent.atomic.AtomicInteger
    val _     = BenchmarkRunner.runMatching(Nil, List(benchmark("plain", false, calls)))
    WarmupExtension.Session.off.budget.spentNanos shouldBe 0L
  }

  "runSized" should "size the warm-up budget to the rows it runs, not to the whole list" in {
    val calls = new java.util.concurrent.atomic.AtomicInteger
    val rows  = List("a.one", "a.two", "b.three").map(benchmark(_, false, calls))
    val (results, session) =
      BenchmarkRunner.runSized(List("a."), rows, WarmupExtension.Session.sized(quick.copy(runCapNanos = None), _))
    results.map(_.name) shouldBe List("a.one", "a.two")
    session.budget.capNanos shouldBe 2 * (quick.rowCapNanos + quick.roundNanos)
  }
