package com.serenity.perf

import scala.util.Random

import cats.effect.IO
import com.serenity.testkit.TestMeasure
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.ui.sdl.{Sdl, SdlGlWindow}
import com.serenity.ui.skia.{GlFrameSettings, SkiaGlContext, SkiaGlFrames, SkiaGlTargets}
import org.jetbrains.skia.{BlendMode, Canvas, Paint, Rect, SamplingMode}

/** What each step of one frame of a moving panel costs on a GL window (#2489, unmerged): the page's copy, the panel's
  * picture over it, and the swap, alone and together, over the whole window and over the panel's own area. Every step
  * is timed until the GPU has finished it, with the swap interval at 0, in an order of its own each round.
  */
object AnimCostSplit:

  private val (width, height) = (LaptopFrameBenchmarks.LogicalWidthPx, LaptopFrameBenchmarks.LogicalHeightPx)
  private val scale           = sys.props.getOrElse("serenity.spike.scale", "2").toInt
  private val rounds          = sys.props.getOrElse("serenity.spike.rounds", "200").toInt
  private val panelArea       = PixelRect(400, 120, 576, 465)
  private val travelPx        = 14

  private def run(sdl: Sdl, window: SdlGlWindow): Unit =
    val context = SkiaGlContext.open(sdl).fold(error => sys.error(error.describe), identity)
    val targets = SkiaGlTargets(context)
    val frames  = SkiaGlFrames(context, targets)
    val caches  = TestMeasure.renderCaches()
    val settings = GlFrameSettings(
      LaptopFrameBenchmarks.cellMetrics,
      LaptopFrameBenchmarks.codeFont,
      width,
      height,
      scale.toDouble,
      caches.surfaceText,
      caches.backendCaches,
      ScreenIdentity(new Object)
    )
    def striped(area: PixelRect, seed: Int)(surface: com.serenity.ui.renderer.RenderSurface): Unit =
      (0 until area.heightPx by 4).foreach { y =>
        surface.pixels.fillPixelRect(
          area.xPx,
          area.yPx + y,
          area.widthPx,
          4,
          RenderColor.fromArgb(0xff000000 | ((seed + y) * 7919))
        )
      }
    frames.draw(settings)(striped(PixelRect(0, 0, width, height), 1)).fold(sys.error, identity)
    val panel = frames.picture(settings, panelArea)(striped(panelArea, 5)).fold(sys.error, identity)
    val made  = targets.ensure(width * scale, height * scale, scale.toDouble).fold(sys.error, identity)
    val copy  = new Paint()
    copy.setBlendMode(BlendMode.SRC)
    val faded = new Paint()
    faded.setAlphaf(0.6f)
    // The panel where it is in this frame and where it was in the one before, which is all of the window that changed.
    val changed = Rect.Companion.makeLTRB(
      panel.area.getLeft,
      panel.area.getTop - travelPx * scale,
      panel.area.getRight,
      panel.area.getBottom + travelPx * scale
    )

    def page(canvas: Canvas): Unit = made.offscreen.draw(canvas, 0, 0, copy)
    def pageIn(area: Rect)(canvas: Canvas): Unit =
      val saved = canvas.save()
      val _     = canvas.clipRect(area)
      page(canvas)
      val _ = canvas.restoreToCount(saved)
    def drawnPanel(canvas: Canvas): Unit =
      val picture = panel.picture
      val _ = canvas.drawImageRect(
        picture,
        Rect.Companion.makeWH(picture.getWidth.toFloat, picture.getHeight.toFloat),
        panel.area,
        SamplingMode.Companion.getLINEAR,
        faded,
        true
      )

    /** Until the work is submitted, and until it is finished. */
    def timed(swap: Boolean)(draw: Canvas => Unit): (Double, Double) =
      context.direct.submit(true)
      val start = System.nanoTime()
      draw(made.window.getCanvas)
      context.direct.flushAndSubmit(made.window, false)
      if swap then sdl.glSwapWindow(window.handle): Unit
      val submitted = System.nanoTime()
      context.direct.submit(true)
      ((submitted - start) / 1e6, (System.nanoTime() - start) / 1e6)

    val steps: List[(String, () => (Double, Double))] = List(
      "page_copy"            -> (() => timed(swap = false)(page)),
      "page_copy.panel_area" -> (() => timed(swap = false)(pageIn(changed))),
      "panel"                -> (() => timed(swap = false)(drawnPanel)),
      "frame_as_merged" -> (() =>
        timed(swap = false) { canvas =>
          page(canvas); drawnPanel(canvas)
        }
      ),
      "frame_as_merged.control" -> (() =>
        timed(swap = false) { canvas =>
          page(canvas); drawnPanel(canvas)
        }
      ),
      "frame_in_panel_area" -> (() =>
        timed(swap = false) { canvas =>
          pageIn(changed)(canvas); drawnPanel(canvas)
        }
      ),
      "swap_alone" -> (() => timed(swap = true)(_ => ())),
      "frame_as_merged.swapped" -> (() =>
        timed(swap = true) { canvas =>
          page(canvas); drawnPanel(canvas)
        }
      ),
      "frame_in_panel_area.swapped" -> (() =>
        timed(swap = true) { canvas =>
          pageIn(changed)(canvas); drawnPanel(canvas)
        }
      )
    )
    val random  = new Random(3)
    def round() = random.shuffle(steps).map((name, step) => name -> step())
    (1 to rounds / 5).foreach(_ => round())
    val all = (1 to rounds).toVector.flatMap(_ => round())
    println(
      s"window ${width * scale}x${height * scale} px, panel ${panel.area.getWidth.toInt}x${panel.area.getHeight.toInt} px, rounds $rounds"
    )
    steps.foreach { (name, _) =>
      val of = all.collect { case (`name`, time) => time }
      def at(quantile: Int, times: Vector[Double]): Double =
        val sorted = times.sorted
        sorted((sorted.size * quantile / 100).min(sorted.size - 1))
      println(
        f"cost.$name%-30s to_submit p50=${at(50, of.map(_._1))}%.3f  gpu_finished p50=${at(50, of.map(_._2))}%.3f p95=${at(95, of.map(_._2))}%.3f ms"
      )
    }
    targets.close()
    context.close()

  def main(args: Array[String]): Unit =
    import cats.effect.unsafe.implicits.global
    val sdl =
      Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)).fold(error => sys.error(error.describe), identity)
    SdlGlWindow
      .open(
        sdl,
        SdlGlWindow.Settings(
          "animation cost",
          width * scale,
          height * scale,
          Some(sys.props.getOrElse("serenity.sdl3.driver", "offscreen"))
        )
      )
      .use {
        case Left(error) => IO.raiseError(new IllegalStateException(s"no window: ${error.describe}"))
        case Right(window) =>
          window.renderer.flatMap(name => IO.println(s"gl_renderer $name")) *>
            window.onSdlThread { owner =>
              println(s"swap interval 0: ${owner.glSetSwapInterval(0)}")
              run(owner, window)
            }
      }
      .unsafeRunSync()
