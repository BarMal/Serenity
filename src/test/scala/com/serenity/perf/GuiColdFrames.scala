package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.state.manager.ScrollCounting
import com.serenity.state.models.{AppState, BufferId}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.WrappedLineCache

/** The cold frames of `buffers.switch_cold_frame.*` as the graphical app draws them. A graphical frontend counts a long
  * document's rows for its scrollbar on another thread after the frame (`ScrollCounting.forFrontend`), while the test
  * caches those rows use count them inside it, as only the terminal does; that count was most of the cold frame's
  * layout. Here the count is handed to an executor that never runs it, so the timed frame is the frame alone, as on
  * screen; the count's own cost belongs to the counting thread.
  */
private[perf] object GuiColdFrames:

  private val Warmups    = 2
  private val Iterations = 12

  private lazy val image = LaptopFrameBenchmarks.frameImage()

  def benchmarks: List[BenchmarkRunner.Benchmark] =
    for
      open <- List(1, 20)
      kind <- MultiBufferFixture.Kind.values.toList
    yield coldFrame(kind, open)

  /** The lines a cold frame of `kind` wraps when it counts its scrollbar's rows later, and when it counts them inside
    * itself, as the terminal does.
    */
  private[perf] def wrapsLaterAndInside(kind: MultiBufferFixture.Kind): (Long, Long) =
    val state = MultiBufferFixture.state(kind, 1, MultiBufferFixture.LaptopSize)
    wrapsDrawing(state, deferred = true) -> wrapsDrawing(state, deferred = false)

  private def wrapsDrawing(state: AppState, deferred: Boolean): Long =
    val caches =
      if deferred then TestMeasure.renderCaches(scrollCounting = ScrollCounting.deferred(_ => (), _ => ()))
      else TestMeasure.renderCaches()
    val _ = LaptopFrameBenchmarks.renderedFrame(state, caches, LaptopFrameBenchmarks.frameImage())
    caches.wrappedLines match
      case counted: WrappedLineCache.Bounded => counted.wrapStats.coldWraps + counted.wrapStats.incrementalWraps
      case other                             => sys.error(s"${other.getClass.getName} does not count its wraps")

  // The count goes to an executor that never runs it: the timed frame is the frame alone, as on screen.
  private def draw(state: AppState) =
    LaptopFrameBenchmarks.renderedFrame(
      state,
      TestMeasure.renderCaches(scrollCounting = ScrollCounting.deferred(_ => (), _ => ())),
      image
    )

  private def coldFrame(kind: MultiBufferFixture.Kind, open: Int): BenchmarkRunner.Benchmark =
    lazy val base = MultiBufferFixture.state(kind, open, MultiBufferFixture.LaptopSize)
    lazy val shown =
      if open == 1 then Vector(base)
      else (2 to open).map(index => MultiBufferFixture.switchTo(base, BufferId(index))).toVector
    val next = new AtomicInteger(0)
    BenchmarkRunner.Benchmark.building(shown)(
      BenchmarkRunner.Benchmark(
        s"skia.buffers.gui_cold_frame.open_$open.${kind.label}",
        Warmups,
        Iterations,
        () => assert(LaptopFrameBenchmarks.hasPixels(draw(shown.head)), "the cold frame drew nothing"),
        () => draw(shown(next.getAndIncrement() % shown.size))
      )
    )
