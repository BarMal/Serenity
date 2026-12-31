package com.serenity.perf

import java.lang.foreign.{FunctionDescriptor, Linker}

import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.ui.sdl.Sdl
import com.serenity.ui.skia.{GlFrameSettings, SkiaGlContext, SkiaGlFrames, SkiaGlTargets}
import org.jetbrains.skia.{BlendMode, IRect, Paint, Rect, SamplingMode, Surface}

/** What moving the kept rows of a scroll costs on a GL window's retained surface, the way the app does it, by way of a
  * second texture, and in one copy (#2489, lever 3). Rows of [[SkiaGlFrameBenchmarks]]: only a real GPU says which is
  * cheaper, as Mesa's software rasteriser makes some copies at once on the calling thread and the rest later.
  *
  * A row is what the SDL thread spends until the work is submitted, starting from an idle GPU; its `gpu_finished` twin
  * goes on until the GPU has done it.
  */
private[perf] object SkiaGlMoveBenchmarks:

  private val Scale        = 2
  private val MarginPx     = 30
  private val ThreeLinesPx = 54
  private val Background   = 0xff202020

  /** A window by its logical size; its surface has [[Scale]] times as many pixels each way. */
  final case class Window(name: String, widthPx: Int, heightPx: Int)

  private val windows = List(Window("1080p", 960, 540), Window("4k", 1920, 1080))

  /** The rows a scroll keeps, and how far down they go: both in the surface's own pixels. */
  final private case class Kept(area: IRect, downPx: Int)

  /** A retained surface scrolled up and down by turns, so its content stays the same however often it is moved. */
  final private[perf] class Scrolled(context: SkiaGlContext, sdl: Sdl, window: Window, way: Way) extends AutoCloseable:

    private val caches     = TestMeasure.renderCaches()
    private val targets    = SkiaGlTargets(context)
    private val frames     = SkiaGlFrames(context, targets)
    private val waitForGpu = glFinish(sdl)
    private val plain      = Paint()
    private val replace    = Paint()
    private val upNext     = Iterator.continually(List(true, false)).flatten

    private val settings = GlFrameSettings(
      TestMeasure.cellMetrics(LaptopFrameBenchmarks.codeFont),
      LaptopFrameBenchmarks.codeFont,
      window.widthPx,
      window.heightPx,
      Scale.toDouble,
      caches.surfaceText,
      caches.backendCaches,
      ScreenIdentity(new Object)
    )

    def surface: Surface =
      targets
        .ensure(window.widthPx * Scale, window.heightPx * Scale, Scale.toDouble)
        .fold(reason => throw new IllegalStateException(reason), _.offscreen)

    replace.setBlendMode(BlendMode.SRC)
    paintPage()

    def finish(): Unit = waitForGpu()

    /** One scroll of three lines: the kept rows moved, the rows it uncovers filled, and all of it submitted. */
    def scroll(): Unit =
      val up = upNext.next()
      way match
        case Way.TwoCopies =>
          val top = if up then MarginPx + ThreeLinesPx else MarginPx
          val rows =
            PixelRect(MarginPx, top, window.widthPx - 2 * MarginPx, window.heightPx - 2 * MarginPx - ThreeLinesPx)
          frames
            .draw(settings) { drawn =>
              drawn.pixelCopying
                .fold(throw new IllegalStateException("the surface copies no pixels"))(
                  _.copyPixels(rows, if up then -ThreeLinesPx else ThreeLinesPx)
                )
              fillUncovered(up)
            }
            .fold(reason => throw new IllegalStateException(reason), identity)
        case Way.OnePass =>
          onePass(kept(up))
          fillUncovered(up)
          submit()

    def close(): Unit =
      targets.close()
      plain.close()
      replace.close()

    private def submit(): Unit =
      val _ = context.direct.flushAndSubmit(surface, false)

    private def kept(up: Boolean): Kept =
      val top    = (if up then MarginPx + ThreeLinesPx else MarginPx) * Scale
      val height = (window.heightPx - 2 * MarginPx - ThreeLinesPx) * Scale
      Kept(
        IRect.Companion.makeXYWH(MarginPx * Scale, top, (window.widthPx - 2 * MarginPx) * Scale, height),
        (if up then -ThreeLinesPx else ThreeLinesPx) * Scale
      )

    /** The page redrawn from a snapshot of itself: Skia shares the surface's texture with the snapshot, and gives the
      * surface another to draw on, so the rows are copied once and so is everything around them.
      */
    private def onePass(moved: Kept): Unit =
      val before = surface.makeImageSnapshot()
      val canvas = surface.getCanvas
      val _      = canvas.clear(Background)
      def carry(left: Int, top: Int, right: Int, bottom: Int, downPx: Int): Unit =
        if right > left && bottom > top then
          val _ = canvas.drawImageRect(
            before,
            Rect.Companion.makeLTRB(left.toFloat, top.toFloat, right.toFloat, bottom.toFloat),
            Rect.Companion.makeLTRB(left.toFloat, (top + downPx).toFloat, right.toFloat, (bottom + downPx).toFloat),
            SamplingMode.Companion.getDEFAULT,
            replace,
            true
          )
      val area   = moved.area
      val top    = area.getTop + moved.downPx
      val bottom = area.getBottom + moved.downPx
      carry(0, 0, surface.getWidth, top, 0)
      carry(0, bottom, surface.getWidth, surface.getHeight, 0)
      carry(0, top, area.getLeft, bottom, 0)
      carry(area.getRight, top, surface.getWidth, bottom, 0)
      carry(area.getLeft, area.getTop, area.getRight, area.getBottom, moved.downPx)
      before.close()

    private def fillUncovered(up: Boolean): Unit =
      val top = if up then window.heightPx - MarginPx - ThreeLinesPx else MarginPx
      (0 until ThreeLinesPx).foreach(row => paintRow(top + row, if up then row else row + 1))

    private def paintPage(): Unit =
      val _ = surface.getCanvas.clear(Background)
      (MarginPx until window.heightPx - MarginPx).foreach(row => paintRow(row, row))
      submit()

    /** In the surface's own pixels, whatever scale the renderer has left its canvas at. */
    private def paintRow(row: Int, seed: Int): Unit =
      val canvas = surface.getCanvas
      val saved  = canvas.save()
      val _      = canvas.resetMatrix()
      plain.setColor(0xff000000 | (seed * 7919))
      val _ = canvas.drawRect(
        Rect.Companion.makeXYWH(
          (MarginPx * Scale).toFloat,
          (row * Scale).toFloat,
          ((window.widthPx - 2 * MarginPx) * Scale).toFloat,
          Scale.toFloat
        ),
        plain
      )
      val _ = canvas.restoreToCount(saved)

  /** How the kept rows are moved. */
  private[perf] enum Way(val label: String):
    case TwoCopies extends Way("two_copies")
    case OnePass   extends Way("one_pass")

  /** `glFinish`, found through SDL and called on its thread. */
  private def glFinish(sdl: Sdl): () => Unit =
    val address = sdl.glProcAddress("glFinish").getOrElse(throw new IllegalStateException("no glFinish in this GL"))
    val handle  = Linker.nativeLinker().downcallHandle(address, FunctionDescriptor.ofVoid())
    () => handle.invokeExact(): Unit

  def benchmarks(context: SkiaGlContext, sdl: Sdl): List[BenchmarkRunner.Benchmark] =
    for
      window <- windows
      way    <- Way.values.toList
      row    <- rowsFor(context, sdl, window, way)
    yield row

  private def rowsFor(context: SkiaGlContext, sdl: Sdl, window: Window, way: Way): List[BenchmarkRunner.Benchmark] =
    lazy val scrolled = Scrolled(context, sdl, window, way)
    def row(suffix: String)(run: => Unit): BenchmarkRunner.Benchmark =
      BenchmarkRunner.Benchmark(
        s"skia_gl.move.${way.label}.${window.name}$suffix",
        8,
        60,
        () => (),
        () => run,
        fixedSampleCount = true,
        freshFixture = Some(() => scrolled.finish())
      )
    List(
      row("")(scrolled.scroll()),
      row(".gpu_finished") {
        scrolled.scroll()
        scrolled.finish()
      }
    )
