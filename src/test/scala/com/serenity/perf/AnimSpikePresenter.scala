package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}

import cats.effect.IO
import com.serenity.keystroke.events.{Event, ModalInsertChar, ToggleCommandRunner}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.Damage
import com.serenity.testkit.{StateManagerOwner, TestMeasure}
import com.serenity.ui.layout.{PixelRect, ViewportSize}
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.ui.sdl.{GlProbe, Sdl, SdlGlWindow}
import com.serenity.ui.skia.{GlFrameSettings, MovingPanel, SkiaGlPresenter}
import org.jetbrains.skia.{IRect, Rect}

/** Animation spike (unmerged): the real palette, moved as a picture through the GL window's own presenter. Each frame
  * is timed from asking for it to the end of its swap, whole round trip to the SDL thread included.
  */
object AnimSpikePresenter:

  given Balance = Balance.default

  private val (width, height) = (LaptopFrameBenchmarks.LogicalWidthPx, LaptopFrameBenchmarks.LogicalHeightPx)
  private val metrics         = LaptopFrameBenchmarks.cellMetrics
  private val grid            = ViewportSize(width / metrics.charWidth, height / metrics.lineHeight)

  private def await[A](future: Future[A]): A = Await.result(future, 30.seconds)

  /** The window's pixels at a grid of points, read just before a swap. */
  final private class Seen(scale: Int):
    val last = AtomicReference(Vector.empty[Vector[Int]])
    val on   = AtomicReference(false)

    def read(sdl: Sdl): Unit =
      if on.get then
        val probe = new GlProbe(sdl)
        last.set(
          (for y <- 5 until height * scale by 23 * scale; x <- 5 until width * scale by 19 * scale
          yield probe.pixel(x, height * scale - 1 - y)).toVector
        )

  private def run(presenter: SkiaGlPresenter, seen: Seen, scale: Int): Unit =
    import cats.effect.unsafe.implicits.global
    StateManagerOwner.scoped:
      val (manager, _) = LaptopFrameBenchmarks.proseStateManager(grid = grid)
      val caches       = TestMeasure.renderCaches()
      val settings = GlFrameSettings(
        metrics,
        LaptopFrameBenchmarks.codeFont,
        width,
        height,
        scale.toDouble,
        caches.surfaceText,
        caches.backendCaches,
        ScreenIdentity(new Object)
      )
      val frames = SkiaGlFrameBenchmarks.Renderer(
        metrics,
        grid,
        render => await(presenter.draw(settings)(render)).fold(reason => sys.error(reason), identity),
        caches
      )
      def state = manager.getCurrentState.unsafeRunSync()
      def after(event: Event) =
        manager.applyEvent(event).unsafeRunSync()
        manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
        state
      def shown(): Vector[Vector[Int]] =
        seen.on.set(true)
        presenter.requestPresent()
        await(presenter.drained())
        seen.on.set(false)
        seen.last.get
      def timed[A](label: String)(work: => A): A =
        val t0     = System.nanoTime()
        val result = work
        println(f"$label.${scale}x ${(System.nanoTime() - t0) / 1e6}%.2f ms")
        result
      val page = state
      frames.render(page, Damage.Everything)
      val _       = after(ToggleCommandRunner)
      val open    = after(ModalInsertChar('s'))
      val opening = DamageProducer.forTransition(page, open)
      frames.render(open, opening)
      val inPlace = shown()
      val at = caches.frameState.previousFloatingSurfaceRectsForSpike.values.maxBy(rect => rect.widthPx * rect.heightPx)
      println(s"palette at $at")
      def device(rect: PixelRect) =
        IRect.Companion.makeXYWH(rect.xPx * scale, rect.yPx * scale, rect.widthPx * scale, rect.heightPx * scale)
      val picture = timed("start.take_picture")(await(presenter.pictureOf(device(at)))).getOrElse(sys.error("none"))
      timed("start.page_back")(frames.render(page, DamageProducer.forTransition(open, page)))
      def pose(next: AnimSpikeMotion.Pose): Unit =
        val (w, h) = (at.widthPx * scale * next.scale, at.heightPx * scale * next.scale)
        val left   = at.xPx * scale + (at.widthPx * scale - w) / 2
        val top    = (at.yPx + next.dy) * scale + (at.heightPx * scale - h) / 2
        presenter.showPanel(
          Some(
            MovingPanel(
              picture,
              Rect.Companion.makeXYWH(left.toFloat, top.toFloat, w.toFloat, h.toFloat),
              next.alpha
            )
          )
        )
        await(presenter.drained())
      pose(AnimSpikeMotion.Pose(255, 0, 1))
      val settled = shown()
      println(
        s"at rest, ${settled.zip(inPlace).count(_ != _)} of ${settled.size} sampled pixels differ from the palette drawn"
      )
      val points = for y <- 5 until height * scale by 23 * scale; x <- 5 until width * scale by 19 * scale yield (x, y)
      points.zip(settled.zip(inPlace)).filter((_, pair) => pair._1 != pair._2).foreach {
        case ((x, y), (now, drawn)) =>
          println(s"  differs at ${x / scale},${y / scale}: $now, drawn $drawn")
      }
      AnimSpikeMotion.play(s"gl_presenter.${scale}x")(pose)
      presenter.showPanel(None)
      await(presenter.drained())
      AnimSpikeMotion.play(s"gl_presenter_page_alone.${scale}x") { _ =>
        presenter.requestPresent()
        await(presenter.drained())
      }

  def main(args: Array[String]): Unit =
    import cats.effect.unsafe.implicits.global
    val sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)).fold(e => sys.error(e.describe), identity)
    List(1, 2).foreach { scale =>
      val seen = Seen(scale)
      SdlGlWindow
        .open(
          sdl,
          SdlGlWindow.Settings(
            "anim spike",
            width * scale,
            height * scale,
            Some(sys.props.getOrElse("serenity.sdl3.driver", "offscreen"))
          )
        )
        .use {
          case Left(error) => IO.println(s"no window: ${error.describe}")
          case Right(window) =>
            window.renderer.flatMap(name => IO.println(s"gl_renderer $name")) >>
              SkiaGlPresenter.open(window, seen.read).use {
                case Left(error)      => IO.println(s"no presenter: ${error.describe}")
                case Right(presenter) => IO.blocking(run(presenter, seen, scale))
              }
        }
        .unsafeRunSync()
    }
