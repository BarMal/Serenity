package com.serenity.perf

import java.lang.foreign.{FunctionDescriptor, Linker}
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import cats.syntax.all.*
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, RenderCaches}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{StateManagerOwner, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect, ViewportSize}
import com.serenity.ui.renderer.{CaretPaint, ScreenIdentity}
import com.serenity.ui.sdl.{Sdl, SdlGlWindow, SdlWindow, WindowBuffers}
import com.serenity.ui.skia.GlFrameSettings

/** What a whole SDL3 frame costs on a real compositor (#2380): the presenter's draw, present (copy, carets,
  * `flushAndSubmit`) and swap, one frame at a time, for the typing, idle and cold frames of [[SkiaGlFrameBenchmarks]]
  * for a caret's blink, which only presents, and for a tick of a fade between themes, which presents with a picture of the
  * whole window over the frame and waits for the GPU, with the swap interval at 1 and at 0 and with and without a `glFinish`
  * after the draw and before the swap. Each runs with presents that copy what the window's buffer lacks
  * (`present=partial`) and with ones that copy the whole frame (`present=whole`); `buffer_age` says which ages the
  * driver told during the partial ones, and where it told none the two are the same.
  *
  * It has no input path, no OS input hop and no pacing loop, so `draw_to_rendered` is the render-plus-present-plus-swap
  * floor of a frame, not a key-to-screen time: set it beside the in-app `render` and `publish_to_paint + paint` rows,
  * not `frame_wait`. Without `glFinish` the GPU's work is not in `draw` or `present` (`flushAndSubmit` only submits)
  * and shows up in `swap` or after it; with it the work moves into the row that waited. Where the driver ignores a swap
  * interval of 0 the two interval columns match, and the header says which interval was accepted.
  *
  * Not part of the perf gate. Run it with
  * `sbt "set app / Test / run / javaOptions ++= Seq(\"-Dserenity.sdl3.library.path=<directory holding libSDL3.so.0>\", \"-Dserenity.sdl3.driver=wayland\")" "app/Test/runMain com.serenity.perf.SkiaGlPresentBenchmarks"`
  * (a `-D` on sbt itself does not reach the forked JVM); the default driver is SDL's `offscreen`, where GL is Mesa's
  * software rasteriser and there is no compositor.
  *
  * The window asks for the laptop benchmarks' logical size (or `-Dserenity.sdl3.window=WIDTHxHEIGHT`), but a tiling
  * compositor gives it the tile's size. `-Dserenity.sdl3.window=fullscreen` asks SDL for the whole display instead,
  * which needs no compositor rule (the call is made from the test, so the SDL binding is unchanged); the header then
  * says what the window and the display came to. Fullscreen may take a compositor's direct path to the screen, which a
  * windowed run does not, so set its `swap` rows beside a windowed run's with that in mind. The window's title is the
  * one `bench/hyprland-float.sh` floats, as the other way to keep a size, and the header says when the window has other
  * pixels than were asked for. `-Dserenity.sdl3.window=granted` asks for no size: the window keeps what the compositor
  * gives it and the header says what that is, for a run that another harness is then matched to.
  */
private[perf] object SkiaGlPresentBenchmarks:

  given Balance = Balance.default

  private val codeFont = LaptopFrameBenchmarks.codeFont

  private val WarmupFrames       = 20
  private val TypedFrames        = 60
  private val ColdFrames         = 30
  private val SettleAttempts     = 100
  private val SettlePauseMs      = 20L
  private val SettleSteady       = 10
  private val FullscreenAttempts = 250
  private val GrantedSteady      = 50
  private val GrantedAttempts    = 250
  private val SwapIntervals      = List(1, 0)
  private val FinishSettings     = List(false, true)
  private val FadeTicks          = 12
  private val BlinkingCaret      = CaretPaint(PixelRect(200, 200, 2, 20), RenderColor.fromArgb(0xffff8000))

  /** How presents are made: from what is known of the window's buffers, or as if nothing were. */
  private[perf] enum Presents(val label: String):
    case Partial extends Presents("partial")
    case Whole   extends Presents("whole")

  /** One run of every row of one kind of present; a pass whose rows are not reported only warms the JVM up. */
  final private[perf] case class Pass(presents: Presents, number: Option[Int])

  /** Both kinds once unreported, then twice with the order turned round, so that neither gains from running later. */
  private[perf] val Passes: List[Pass] =
    val order = Presents.values.toList
    order.map(Pass(_, None)) ++ order.map(Pass(_, Some(1))) ++ order.reverse.map(Pass(_, Some(2)))

  /** `buffers`, remembering every age it told. */
  final private class WatchedBuffers(buffers: WindowBuffers, told: AtomicReference[Set[Int]]) extends WindowBuffers:

    def age: Option[Int] =
      val known = buffers.age
      val _     = told.updateAndGet(_ ++ known)
      known

    export buffers.swap

  /** `glFinish`, found through SDL on the SDL thread and called on it. */
  private def glFinish(window: SdlGlWindow): IO[Option[() => Unit]] =
    window.onSdlThread { sdl =>
      sdl.glProcAddress("glFinish").map { address =>
        val handle = Linker.nativeLinker().downcallHandle(address, FunctionDescriptor.ofVoid())
        () => handle.invokeExact(): Unit
      }
    }

  /** The window's pixel size and scale once SDL has told it, as the logical size the renderer lays out for. */
  private[perf] def settledLogicalSize(window: SdlGlWindow): IO[(Int, Int, Double)] =
    def settle(attempts: Int): IO[Unit] =
      window.takeResize.flatMap {
        case Some(_) => IO.unit
        case None =>
          if attempts <= 0 then IO.unit
          else IO.sleep(SettlePauseMs.millis) *> settle(attempts - 1)
      }
    for
      _      <- settle(SettleAttempts)
      pixels <- window.pixelSize
      scale  <- window.deviceScale
    yield (math.round(pixels._1 / scale).toInt, math.round(pixels._2 / scale).toInt, scale)

  private def cells(
    frames: SdlPresentedFrames,
    renderer: SkiaGlFrameBenchmarks.Frames,
    before: AppState,
    after: AppState
  ): List[(String, Vector[FrameStamps])] =
    val forward  = DamageProducer.forTransition(before, after)
    val backward = DamageProducer.forTransition(after, before)
    val steps    = Iterator.continually(List(after -> forward, before -> backward)).flatten
    val blinks   = Iterator.continually(List(List(BlinkingCaret), Nil)).flatten
    val fades    = Iterator.continually((1 to FadeTicks).map(tick => 1f - tick.toFloat / (FadeTicks + 1))).flatten
    renderer.render(before, Damage.Everything)
    List(
      "typing" -> frames.measure(WarmupFrames, TypedFrames) { () =>
        val (state, damage) = steps.next()
        renderer.render(state, damage)
      },
      "idle"  -> frames.measure(WarmupFrames, TypedFrames)(() => renderer.render(after, Damage.Nothing)),
      "blink" -> frames.measure(WarmupFrames, TypedFrames)(() => frames.carets(blinks.next())),
      "theme_fade" -> frames.withWholePicture(_.clearViewport(before.persisted.theme.background)) { showAt =>
        frames.measure(WarmupFrames, TypedFrames)(() => showAt(fades.next()))
      },
      "cold"  -> frames.measure(2, ColdFrames)(() => renderer.render(after, Damage.Everything))
    )

  private def runFinishSetting(
    window: SdlGlWindow,
    pass: Pass,
    finish: Option[() => Unit],
    settings: RenderCaches => GlFrameSettings,
    metrics: CellMetrics,
    grid: ViewportSize,
    before: AppState,
    after: AppState
  ): IO[List[String]] =
    val caches = RenderCaches.create()
    val ages   = new AtomicReference(Set.empty[Int])
    val name   = s"present=${pass.presents.label}" + pass.number.fold("")(number => s" pass=$number")
    val buffers: (Sdl, SdlWindow) => WindowBuffers = pass.presents match
      case Presents.Partial => (sdl, handle) => WatchedBuffers(WindowBuffers.of(sdl, handle), ages)
      case Presents.Whole   => WindowBuffers.unknown
    SdlPresentedFrames.open(window, settings(caches), finish, buffers = buffers).use {
      case Left(error) => IO.raiseError(new IllegalStateException(s"no presenter: ${error.describe}"))
      case Right(frames) =>
        val renderer = SkiaGlFrameBenchmarks.Renderer(metrics, grid, render => frames.frame(render), caches)
        val rows = SwapIntervals.flatTraverse { interval =>
          frames.setSwapInterval(interval).map {
            case Left(error) => List(s"swap interval $interval refused: ${error.describe}")
            case Right(()) =>
              cells(frames, renderer, before, after).map { (transition, stamps) =>
                val label = s"$name swap_interval=$interval finish=${finish.isDefined} $transition"
                val note  = if stamps.forall(_.isOrdered) then "" else "  [stamps out of order]"
                PresentRows.of(stamps).describe(label) + note
              }
          }
        }
        rows.map(_ :+ s"$name buffer_age=${ages.get.toList.sorted.mkString("{", ",", "}")}")
    }

  /** The size the window is expected to come to once it has been asked for, what to say if it did not, and what was
    * found out on the way.
    */
  final private[perf] case class Expectation(logical: (Int, Int), fix: String, notes: List[String])

  private[perf] def arrange(window: SdlGlWindow, request: WindowRequest): IO[Expectation] =
    request match
      case WindowRequest.Logical(width, height) =>
        IO.pure(
          Expectation(
            (width, height),
            s"float it with `bench/hyprland-float.sh on $width $height` before the run, or ask for fullscreen",
            Nil
          )
        )
      case WindowRequest.Fullscreen => fullscreen(window)
      case WindowRequest.Granted =>
        for
          // A compositor may size the window only once its first frame shows it.
          _      <- window.clearAndSwap(0.0f, 0.0f, 0.0f)
          pixels <- SdlPresentWindow.settledPixels(window, GrantedSteady, GrantedAttempts, SettlePauseMs.millis)
          scale  <- window.deviceScale
        yield grantedExpectation(pixels, scale)

  /** A window nothing was asked of is expected to have the size it has. */
  private[perf] def grantedExpectation(pixels: (Int, Int), scale: Double): Expectation =
    val logical = (math.round(pixels._1 / scale).toInt, math.round(pixels._2 / scale).toInt)
    Expectation(
      logical,
      "the window changed size after it was read",
      List(
        s"granted: window ${pixels._1}x${pixels._2}px, ${logical._1}x${logical._2} logical at scale $scale " +
          "(no size was asked for)"
      )
    )

  private def fullscreen(window: SdlGlWindow): IO[Expectation] =
    val fallback = (WindowRequest.default.width, WindowRequest.default.height)
    SdlPresentWindow.FullscreenCalls.load(sys.props.toMap) match
      case Left(reason) =>
        IO.pure(Expectation(fallback, "fullscreen was not available", List(s"fullscreen_unavailable: $reason")))
      case Right(calls) =>
        for
          before  <- window.pixelSize
          entered <- window.onSdlThread(_ => calls.enter(window.handle))
          pixels <- SdlPresentWindow.settledPixels(
            window,
            SettleSteady,
            FullscreenAttempts,
            SettlePauseMs.millis,
            awayFrom = Some(before)
          )
          display <- window.onSdlThread(_ => calls.displaySize(window.handle))
          scale   <- window.deviceScale
        yield
          val logical = display.fold(fallback)(shown => (shown.logicalWidth, shown.logicalHeight))
          val refused = Option.unless(entered)("fullscreen_refused: SDL_SetWindowFullscreen returned false")
          val shown =
            s"fullscreen: window ${pixels._1}x${pixels._2}px, display ${logical._1}x${logical._2} logical at scale $scale"
          Expectation(
            logical,
            "fullscreen did not give the whole display (a bar or reserved area, or the compositor kept it windowed)",
            refused.toList :+ shown
          )

  def main(args: Array[String]): Unit =
    BenchmarkMain.run:
      StateManagerOwner.scoped:
        import cats.effect.unsafe.implicits.global
        val sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
          case Right(loaded) => loaded
          case Left(error)   => sys.error(s"libSDL3 did not load: ${error.describe}")
        val driver  = sys.props.getOrElse("serenity.sdl3.driver", "offscreen")
        val request = WindowRequest.parse(sys.props.toMap)
        val asked = request match
          case WindowRequest.Logical(width, height) => (width, height)
          case WindowRequest.Fullscreen | WindowRequest.Granted =>
            (WindowRequest.default.width, WindowRequest.default.height)
        val lines = SdlGlWindow
          .open(sdl, SdlGlWindow.Settings(SdlPresentWindow.Title, asked._1, asked._2, Some(driver)))
          .use {
            case Left(error)   => IO.raiseError(new IllegalStateException(s"no GL window: ${error.describe}"))
            case Right(window) => report(window, driver, request)
          }
          .unsafeRunSync()
        lines.foreach(println)

  private def report(window: SdlGlWindow, driver: String, request: WindowRequest)(using
    IORuntime,
    StateManagerOwner
  ): IO[List[String]] =
    for
      expected   <- arrange(window, request)
      size       <- settledLogicalSize(window)
      renderer   <- window.renderer
      pixels     <- window.pixelSize
      finishCall <- glFinish(window)
      (logicalW, logicalH, scale) = size
      metrics                     = TestMeasure.cellMetrics(codeFont)
      grid                        = ViewportSize(logicalW / metrics.charWidth, logicalH / metrics.lineHeight)
      (before, after)             = TypingTransition.of(LaptopFrameBenchmarks.proseStateManager(grid = grid)._1)
      settings = (caches: RenderCaches) =>
        GlFrameSettings(
          metrics,
          codeFont,
          logicalW,
          logicalH,
          scale,
          caches.surfaceText,
          caches.backendCaches,
          ScreenIdentity(new Object)
        )
      header = List(
        s"skia_gl_present: driver=$driver renderer=$renderer window=${pixels._1}x${pixels._2}px scale=$scale " +
          s"vsync_at_open=${window.vsync} glFinish=${finishCall.isDefined}"
      ) ++ expected.notes ++
        SdlPresentWindow.sizeNote(expected.logical, pixels, scale, expected.fix).toList
      rows <- FinishSettings.flatTraverse { finish =>
        if finish && finishCall.isEmpty then IO.pure(List("finish=true skipped: glFinish not found"))
        else
          val wait = Option.when(finish)(finishCall).flatten
          Passes.flatTraverse(pass =>
            runFinishSetting(window, pass, wait, settings, metrics, grid, before, after)
              .map(rows => if pass.number.isDefined then rows else Nil)
          )
      }
    yield header ++ rows
