package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.Await
import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.PersistedFrameFixture
import com.serenity.diagnostics.{FramePhase, FramePhaseClock, FrameTimings, PaintSource}
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, CursorPosition, Damage}
import com.serenity.testkit.{SdlNativeTest, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, FrameGeometry, PixelRect, ViewportSize}
import com.serenity.ui.renderer.{CaretPaint, FakeRenderTarget, ScreenIdentity, SurfaceGeometry, SurfaceView, ThumbPaint}
import com.serenity.ui.sdl.{GlProbe, Sdl}
import com.serenity.ui.skia.{SkiaGlPresenter, SkiaGlWindowFixture, SkiaRasterSurfaceFactory}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The application's frames painted into a GL window (#2380), on SDL's `offscreen` driver through `sbt sdlNativeTest`.
  * What a frame leaves on the GL surface is `GlFrameCountNativeSpec`'s; this is what the painter asks for, and where
  * the carets land. The framebuffer is read just before each swap.
  */
@DoNotDiscover
class SdlFramePainterNativeSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture with SkiaGlWindowFixture:

  override protected lazy val logicalW: Int = 400
  override protected lazy val logicalH: Int = 300

  private val spec = codeFont

  private val display =
    RuntimeDisplayState.Snapshot(
      spec,
      textFont,
      uiFont,
      cellMetrics,
      cellMetrics,
      cellMetrics
    )

  private def stateAt(column: Int): AppState = stateOf("hello\nworld", CursorPosition(0, column), dirty = false)

  /** What the Swing window is given to fill over the frame of `state`, which the GL window has to show too. */
  private def swingWindowOf(state: AppState): FakeRenderTarget =
    val fake = new FakeRenderTarget(cellMetrics, viewport, logicalW, logicalH, DeviceScale(1.0, 1.0))
    TargetFramePainter(fake, SkiaRasterSurfaceFactory).paintFull(
      state,
      cursorVisible = true,
      None,
      display,
      Damage.Everything,
      TestMeasure.renderCaches()
    )
    fake

  private def caretsOf(state: AppState): List[CaretPaint] = swingWindowOf(state).overlayCarets.last

  private def thumbsOf(state: AppState): List[ThumbPaint] = swingWindowOf(state).thumbs.get.last

  final private class Painting(
      val presenter: SkiaGlPresenter,
      val timings: FrameTimings,
      swaps: () => Vector[List[Vector[Int]]]
  ):
    val caches: RenderCaches = TestMeasure.renderCaches()
    private val identity     = ScreenIdentity(new Object)
    private val failures     = new AtomicReference(Vector.empty[String])
    private val places       = new AtomicReference(Vector.empty[PixelRect])
    private val caretLines   = new AtomicReference(Vector.empty[Option[Int]])
    private val chromes      = new AtomicReference(Vector.empty[(AppState, Int)])

    private val resizing = new AtomicReference(Option.empty[SurfaceView])

    private def viewOf(widthPx: Int, heightPx: Int): SurfaceView = new SurfaceView:
      def metrics: CellMetrics       = cellMetrics
      def viewportSize: ViewportSize = cellMetrics.viewportSize(widthPx, heightPx)
      def geometry: SurfaceGeometry  = SurfaceGeometry(widthPx, heightPx, DeviceScale(1.0, 1.0), identity)

    private val open    = viewOf(logicalW, logicalH)
    private val current = new AtomicReference(open)

    private val painter = new SdlFramePainter(
      presenter,
      () => resizing.getAndSet(None).fold(current.get)(current.getAndSet),
      reason =>
        val _ = failures.updateAndGet(_ :+ reason)
      ,
      timings,
      place =>
        val _ = places.updateAndGet(_ :+ place)
      ,
      line =>
        val _ = caretLines.updateAndGet(_ :+ line)
      ,
      (state, view) =>
        val _ = chromes.updateAndGet(_ :+ (state, view.geometry.logicalWidthPx))
    )

    def full(state: AppState, cursorVisible: Boolean, damage: Damage = Damage.Everything): Unit =
      painter.paintFull(state, cursorVisible, None, display, damage, caches)

    def cursor(state: AppState, cursorVisible: Boolean): Unit =
      painter.paintCursor(state, cursorVisible, None, display, Damage.Nothing, caches)

    /** The window becomes this size as soon as the next paint has looked at it. */
    def resizeDuringNextPaint(widthPx: Int, heightPx: Int): Unit = resizing.set(Some(viewOf(widthPx, heightPx)))

    /** Where the painter said text is being typed, once for each paint. */
    def typedAt: Vector[PixelRect] = places.get

    /** The caret line the painter said each frame showed, once for each paint. */
    def caretLinesShown: Vector[Option[Int]] = caretLines.get

    def reported: Vector[String] = failures.get

    /** The state and the width of the view the window's chrome was told of, once for each frame drawn. */
    def chromeTold: Vector[(AppState, Int)] = chromes.get

    /** What each swap so far showed at the points, once everything asked for has been shown. */
    def shown: Vector[List[Vector[Int]]] =
      Await.result(presenter.drained(), 10.seconds)
      swaps()

  private def painting[A](points: List[(Int, Int)])(use: Painting => A): A =
    val seen = new AtomicReference(Vector.empty[List[Vector[Int]]])
    def read(sdl: Sdl): Unit =
      val probe = new GlProbe(sdl)
      val _     = seen.updateAndGet(_ :+ points.map((x, y) => probe.pixel(x, logicalH - 1 - y)))
    val timings = FrameTimings()
    onWindowOf(logicalW, logicalH) { window =>
      SkiaGlPresenter.open(window, read, timings).use {
        case Right(presenter) => IO.blocking(use(new Painting(presenter, timings, () => seen.get)))
        case Left(error)      => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
      }
    }

  private def middleOf(rect: PixelRect): (Int, Int) = (rect.xPx + rect.widthPx / 2, rect.yPx + rect.heightPx / 2)

  private def rgba(caret: CaretPaint): Vector[Int] = rgba(caret.color)

  private def rgba(color: RenderColor): Vector[Int] =
    Vector(color.argb >> 16 & 0xff, color.argb >> 8 & 0xff, color.argb & 0xff, 255)

  private val state = stateAt(2)
  private val caret = caretsOf(state).head
  private val moved = stateAt(4)
  private val next  = caretsOf(moved).head

  "Painting a frame into a GL window" should "show it once, with its carets where the Swing window has them" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect))) { window =>
      window.full(state, cursorVisible = true)
      window.shown shouldBe Vector(List(rgba(caret)))
      window.presenter.drawnFrames shouldBe 1
      window.reported shouldBe empty
    }

  it should "tell the window's chrome of each frame it draws, at the size it was drawn, and not of a caret's blink" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect))) { window =>
      window.full(state, cursorVisible = true)
      window.resizeDuringNextPaint(500, 400)
      window.full(moved, cursorVisible = true)
      window.cursor(moved, cursorVisible = false)
      window.full(state, cursorVisible = true)
      window.chromeTold shouldBe Vector((state, logicalW), (moved, logicalW), (state, 500))
    }

  it should "show no caret while the cursor is hidden" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect))) { window =>
      window.full(state, cursorVisible = true)
      val _ = window.shown
      window.full(state, cursorVisible = false)
      window.shown should have size 2
      window.shown.last should not be List(rgba(caret))
    }

  it should "move the caret with the frame that moves it" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect), middleOf(next.rect))) { window =>
      window.full(state, cursorVisible = true)
      val _ = window.shown
      window.full(moved, cursorVisible = true)
      val List(old, current) = window.shown.last: @unchecked
      old should not be rgba(caret)
      current shouldBe rgba(next)
    }

  it should "show the scrollbar thumb where the Swing window has it, also while the caret blinks" taggedAs SdlNativeTest in {
    val long  = stateOf(codeLines.mkString("\n"), CursorPosition(0, 2), dirty = false)
    val thumb = thumbsOf(long).head
    painting(List(middleOf(thumb.rect))) { window =>
      window.full(long, cursorVisible = true)
      val _ = window.shown
      window.cursor(long, cursorVisible = false)
      val _ = window.shown
      window.full(state, cursorVisible = true)
      val List(full, blink, short) = window.shown.toList: @unchecked
      full shouldBe List(rgba(thumb.color))
      blink shouldBe full
      short should not be full
    }
  }

  it should "draw the whole frame for the size the window had when it began" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect))) { window =>
      window.resizeDuringNextPaint(widthPx = 40, heightPx = 40)
      window.full(state, cursorVisible = true)
      window.shown shouldBe Vector(List(rgba(caret)))
    }

  it should "say where the caret is, hidden or not, for the input method's candidates" taggedAs SdlNativeTest in
    painting(Nil) { window =>
      window.full(state, cursorVisible = true)
      window.cursor(state, cursorVisible = false)
      window.full(moved, cursorVisible = true)
      window.typedAt shouldBe Vector(caret.rect, caret.rect, next.rect)
    }

  it should "say where the caret of a focused field is, ahead of the document's" taggedAs SdlNativeTest in
    painting(Nil) { window =>
      window.full(state, cursorVisible = true)
      window.caches.frameState.rememberFieldCaret(Some(PixelRect(50, 60, 1, 14)))
      window.cursor(state, cursorVisible = true)
      window.typedAt.last shouldBe PixelRect(50, 60, 1, 14)
    }

  it should "say which line each frame shows the caret on, for the renderer trial (#3044)" taggedAs SdlNativeTest in
    painting(Nil) { window =>
      window.full(state, cursorVisible = true)
      window.cursor(moved, cursorVisible = false)
      val lines = List(state, moved).map(FrameGeometry.focusedCaret(_).map((_, position) => position.line))
      lines.head should not be empty
      window.caretLinesShown shouldBe lines.toVector
    }

  "Painting the cursor alone" should "show the frame again with or without it, and draw nothing" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect))) { window =>
      window.full(state, cursorVisible = true)
      val _ = window.shown
      window.cursor(state, cursorVisible = false)
      val _ = window.shown
      window.cursor(state, cursorVisible = true)
      val List(before, off, on) = window.shown.toList: @unchecked
      before shouldBe on
      off should not be on
      window.presenter.drawnFrames shouldBe 1
    }

  it should "paint a whole frame when there is none to show it over" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect))) { window =>
      window.cursor(state, cursorVisible = true)
      window.shown shouldBe Vector(List(rgba(caret)))
      window.presenter.drawnFrames shouldBe 1
    }

  it should "be timed like a frame, from its publishing to the swap" taggedAs SdlNativeTest in
    painting(List(middleOf(caret.rect))) { window =>
      window.timings.setEnabled(true)
      window.full(state, cursorVisible = true)
      val _ = window.shown
      window.cursor(state, cursorVisible = false)
      val _       = window.shown
      val summary = window.timings.drain()
      summary.paints shouldBe Map(PaintSource.Swap -> 2)
      summary.phases(FramePhase.PaintWait).count shouldBe 2
      summary.phases(FramePhase.Paint).count shouldBe 2
    }

  "The hand-over of a frame to the render thread" should "be clocked apart from its layout, draw and flush" taggedAs SdlNativeTest in
    painting(Nil) { window =>
      val started = System.nanoTime()
      window.full(state, cursorVisible = true)
      val took  = System.nanoTime() - started
      val split = FramePhaseClock.split(FramePhaseClock.Snapshot(0L, 0L), window.caches.framePhases.snapshot)
      split(FramePhase.RenderHandOver) should be > 0L
      split.values.sum should be <= took
    }

  "A frame that cannot be drawn" should "be reported, and the window left as it was" taggedAs SdlNativeTest in {
    val closed = painting(Nil) { window =>
      window.full(state, cursorVisible = true)
      val _ = window.shown
      window
    }
    closed.full(moved, cursorVisible = true)
    closed.reported should have size 1
    closed.presenter.presentedFrames shouldBe 1
  }
