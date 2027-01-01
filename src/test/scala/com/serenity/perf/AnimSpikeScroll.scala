package com.serenity.perf

import java.util.concurrent.locks.LockSupport

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}

import cats.effect.IO
import com.serenity.keystroke.events.{PageDown, PageUp, ScrollDown, ScrollUp}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.Damage
import com.serenity.testkit.{StateManagerOwner, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.ui.sdl.{Sdl, SdlGlWindow}
import com.serenity.ui.skia.{GlFrameSettings, SkiaGlPresenter}

/** Spike (unmerged): whether a held scroll leaves frames waiting on the GPU. Frames start as the app's do, one interval
  * after the one before or at once when late, each waiting for its drawing but not for its present. The lag is what the
  * last frame of a hold takes, from its start until the GPU has finished it: what a hand on the wheel sees.
  */
object AnimSpikeScroll:

  given Balance = Balance.default

  enum Limit:
    case NoLimit, FinishOwn, FinishPrevious

  private val (width, height) = (LaptopFrameBenchmarks.LogicalWidthPx, LaptopFrameBenchmarks.LogicalHeightPx)
  private val metrics         = LaptopFrameBenchmarks.cellMetrics
  private val grid            = ViewportSize(width / metrics.charWidth, height / metrics.lineHeight)
  private val HoldFrames      = sys.props.getOrElse("serenity.spike.frames", "60").toInt
  private val Holds           = sys.props.getOrElse("serenity.spike.holds", "12").toInt
  private val paging          = sys.props.get("serenity.spike.page").isDefined

  final private case class Hold(lagMs: Double, toSwapMs: Double, framesPerSecond: Double, drawMs: Double)

  private def await[A](future: Future[A]): A = Await.result(future, 30.seconds)

  private def run(presenter: SkiaGlPresenter, scale: Int): Unit =
    import cats.effect.unsafe.implicits.global
    StateManagerOwner.scoped:
      val (manager, _) = LaptopFrameBenchmarks.proseStateManager(paragraphs = 2000, grid = grid)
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
      frames.render(state, Damage.Everything)

      def frame(down: Boolean): Unit =
        val before = state
        val event =
          if paging then if down then PageDown else PageUp
          else if down then ScrollDown(3)
          else ScrollUp(3)
        manager.applyEvent(event).unsafeRunSync()
        val after = state
        frames.render(after, DamageProducer.forTransition(before, after))
        if after.eq(before) then sys.error("the page did not move")
        presenter.requestPresent()

      def hold(hz: Int, count: Int): Hold =
        val interval = (1e9 / hz).toLong
        val begun    = System.nanoTime()
        val (lastStart, drawing) = (0 until count).foldLeft((begun - interval, 0L)) {
          case ((previous, spent), n) =>
            LockSupport.parkNanos(previous + interval - System.nanoTime())
            val start = System.nanoTime()
            frame(down = n < (count + 1) / 2)
            (start, spent + System.nanoTime() - start)
        }
        await(presenter.drained())
        val swapped = System.nanoTime()
        await(presenter.gpuFinished())
        val done = System.nanoTime()
        Thread.sleep(50)
        Hold(
          (done - lastStart) / 1e6,
          (swapped - lastStart) / 1e6,
          count * 1e9 / (done - begun),
          drawing / 1e6 / count
        )

      def limit(next: Limit): Unit =
        SkiaGlPresenter.finishEachPresent.set(next == Limit.FinishOwn)
        SkiaGlPresenter.finishPreviousPresent.set(next == Limit.FinishPrevious)

      def report(label: String, holds: Vector[Hold]): Unit =
        def at(quantile: Int, of: Hold => Double) =
          val sorted = holds.map(of).sorted
          sorted((sorted.size * quantile / 100).min(sorted.size - 1))
        println(
          f"$label%-36s n=${holds.size} lag p50=${at(50, _.lagMs)}%.1f p95=${at(95, _.lagMs)}%.1f ms  " +
            f"to_swap p50=${at(50, _.toSwapMs)}%.1f ms  fps=${at(50, _.framesPerSecond)}%.1f  app_wait=${at(50, _.drawMs)}%.1f ms"
        )

      (1 to 4).foreach(_ => hold(60, HoldFrames))
      val rates = sys.props.get("serenity.spike.rates").map(_.split(',').toList.map(_.toInt))
      for hz <- rates.getOrElse(if paging then List(30, 60) else List(30, 60, 120)) do
        val rounds = (0 until Holds).toVector.map { _ =>
          Limit.values.toVector.flatMap { next =>
            limit(next)
            Vector((next, 2), (next, HoldFrames)).map((mode, count) => (mode, count) -> hold(hz, count))
          }
        }.flatten
        for next <- Limit.values; count <- List(2, HoldFrames) do
          report(
            s"${if paging then "page" else "scroll"}.${scale}x.${hz}fps.$next.${if count == 2 then "single" else "held"}",
            rounds.collect { case ((`next`, `count`), held) => held }
          )
      limit(Limit.NoLimit)

  def main(args: Array[String]): Unit =
    import cats.effect.unsafe.implicits.global
    val sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)).fold(e => sys.error(e.describe), identity)
    sys.props.getOrElse("serenity.spike.scales", "1,2").split(',').toList.map(_.toInt).foreach { scale =>
      SdlGlWindow
        .open(
          sdl,
          SdlGlWindow.Settings(
            "held scroll",
            width * scale,
            height * scale,
            Some(sys.props.getOrElse("serenity.sdl3.driver", "offscreen"))
          )
        )
        .use {
          case Left(error) => IO.println(s"no window: ${error.describe}")
          case Right(window) =>
            val interval = sys.props.getOrElse("serenity.spike.swap", "0").toInt
            window.renderer.flatMap(name => IO.println(s"gl_renderer $name swap_interval $interval")) >>
              window
                .onSdlThread(_.glSetSwapInterval(interval))
                .flatMap(set => IO.println(s"swap interval set: $set")) >>
              SkiaGlPresenter.open(window).use {
                case Left(error)      => IO.println(s"no presenter: ${error.describe}")
                case Right(presenter) => IO.blocking(run(presenter, scale))
              }
        }
        .unsafeRunSync()
    }
