package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import cats.effect.unsafe.implicits.global
import com.serenity.SkiaFrames
import com.serenity.state.models.Damage
import com.serenity.testkit.{BundledFontSpecs, StateManagerOwner, TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.{FontSpec, FrameOutput, RendererFramePlanner, ScreenIdentity}
import org.jetbrains.skia.Graphics

/** A full frame of prose in another font each time, as when a writer tries fonts and sizes: every frame after the first
  * round finds its glyphs drawn already, unless Skia has let them go to stay within its limits (#3426).
  */
private[perf] object FontSwitchFrames:

  private val fonts: Vector[FontSpec] =
    for
      size   <- Vector.range(11, 21).map(_.toFloat)
      family <- Vector(BundledFontSpecs.notoSans, BundledFontSpecs.notoSerif, BundledFontSpecs.courierPrime)
    yield family(size)

  def benchmark(using StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val frames = Frames()
    BenchmarkRunner.Benchmark.building(frames)(
      BenchmarkRunner.Benchmark(
        "laptop.render.font_switch_frame_2x.skia_raster",
        2,
        fonts.size,
        () => frames.verify(),
        () => frames.next()
      )
    )

  final private class Frames()(using StateManagerOwner):
    private val (manager, _) = LaptopFrameBenchmarks.proseStateManager()
    private val state        = manager.getCurrentState.unsafeRunSync()
    private val caches       = TestMeasure.renderCaches()
    private val frame        = LaptopFrameBenchmarks.frameImage(SkiaFrames)
    private val screen       = ScreenIdentity(this)
    private val uiFont       = TestFontSpecs.logical("SansSerif", 12f)
    private val uiMetrics    = TestMeasure.cellMetrics(uiFont)
    private val upcoming     = Iterator.continually(fonts).flatten

    def next(): Unit =
      val font    = upcoming.next()
      val metrics = TestMeasure.cellMetrics(font)
      val (width, height) =
        (LaptopFrameBenchmarks.LogicalWidthPx, LaptopFrameBenchmarks.LogicalHeightPx)
      val grid = ViewportSize(width / metrics.charWidth, height / metrics.lineHeight)
      val surface = SkiaFrames.surfaceOver(
        frame,
        metrics,
        font,
        width,
        height,
        LaptopFrameBenchmarks.DeviceScale,
        persists = true,
        caches,
        Some(screen)
      )
      val _ = RendererFramePlanner.renderFrame(
        state,
        cursorVisible = false,
        surface,
        grid,
        caches.authoritativeScene.forState(state, grid, font, font),
        font,
        font,
        uiFont,
        metrics,
        uiMetrics,
        None,
        Some(FrameOutput(screen, new AtomicReference(None))),
        Damage.Everything,
        caches = caches
      )

    /** Skia keeps the glyphs of every font in the round: it drops some only once it reaches its limit. */
    def verify(): Unit =
      fonts.foreach(_ => next())
      val (used, limit) = (Graphics.Companion.getFontCacheCountUsed, Graphics.Companion.getFontCacheCountLimit)
      assert(used >= fonts.size, s"only $used fonts' glyphs are kept after ${fonts.size} fonts")
      assert(used < limit, s"$used fonts' glyphs reach the limit of $limit")
      System.err.println(s"font_switch: $used of $limit glyph cache entries")
