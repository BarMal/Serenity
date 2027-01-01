package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future, Promise}

import cats.effect.IO
import com.serenity.keystroke.events.{Event, ModalInsertChar, ToggleCommandRunner}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{Damage, UiSurface}
import com.serenity.testkit.{StateManagerOwner, TestMeasure}
import com.serenity.ui.layout.{PixelRect, ViewportSize}
import com.serenity.ui.renderer.{OverlayViewModel, ScreenIdentity, TextOverlayRenderer}
import com.serenity.ui.sdl.{GlProbe, Sdl, SdlGlWindow}
import com.serenity.ui.skia.{GlFrameSettings, MovingPanel, SkiaGlPresenter}
import org.jetbrains.skia.{IRect, Image, Rect}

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
    val all  = AtomicReference(Vector.empty[Vector[Vector[Int]]])

    def read(sdl: Sdl): Unit =
      if on.get then
        val probe = new GlProbe(sdl)
        last.set(
          (for y <- 5 until height * scale by 23 * scale; x <- 5 until width * scale by 19 * scale
          yield probe.pixel(x, height * scale - 1 - y)).toVector
        )
        all.updateAndGet(_ :+ last.get)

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
      presenter.showPanel(None)
      await(presenter.drained())

      // --- what starting costs: today's opening frame, then the same with the panel on a surface of its own
      val closing = DamageProducer.forTransition(open, page)
      val scene =
        caches.authoritativeScene.forState(open, grid, LaptopFrameBenchmarks.codeFont, LaptopFrameBenchmarks.textFont)
      val palette = OverlayViewModel
        .fromState(open, scene)
        .all
        .filterNot(_.surfaceId.exists(id => id == UiSurface.TabBarSurfaceId || id == UiSurface.StatusLineSurfaceId))
        .maxBy(view => view.rect.width * view.rect.height)
      val uiFont = com.serenity.testkit.TestFontSpecs.logical("SansSerif", 12f)
      def ownPicture(): Image = await(
        presenter.pictureDrawn(settings, device(at)) { surface =>
          surface.text.setFont(uiFont)
          TextOverlayRenderer.render(
            surface,
            palette,
            open.persisted.theme,
            open.persisted.config,
            cursorVisible = false,
            uiFont,
            metrics,
            caches.measuredAdvances,
            grid
          )
        }
      ).getOrElse(sys.error("no picture"))
      def samples(count: Int)(work: => Unit)(undo: => Unit): Vector[Double] =
        (0 until count).toVector.map { _ =>
          val t0 = System.nanoTime()
          work
          val ms = (System.nanoTime() - t0) / 1e6
          undo
          ms
        }
      def report(label: String, all: Vector[Double]): Unit =
        val ms = all.drop(all.size / 3).sorted
        println(
          f"$label.${scale}x  n=${ms.size} p50=${ms(ms.size / 2)}%.2f ms p95=${ms(ms.size * 95 / 100)}%.2f ms max=${ms.last}%.2f ms"
        )
      def shownNow(): Unit =
        presenter.requestPresent()
        await(presenter.drained())
      val first = AnimSpikeMotion.poses(AnimSpikeMotion.motions.head, 144).head
      def startMoving(): Unit =
        val image = ownPicture()
        val whole = device(at)
        presenter.showPanel(
          Some(
            MovingPanel(
              image,
              Rect.Companion
                .makeLTRB(whole.getLeft.toFloat, whole.getTop.toFloat, whole.getRight.toFloat, whole.getBottom.toFloat),
              first.alpha
            )
          )
        )
        await(presenter.drained())
      val typingOnly = sys.props.get("serenity.spike.only").contains("typing")
      (1 to (if typingOnly then 0 else 1)).foreach { round =>
        report(
          s"open.as_today.$round",
          samples(90) { frames.render(open, opening); shownNow() } { frames.render(page, closing); shownNow() }
        )
        report(
          s"open.first_motion_frame.$round",
          samples(90)(startMoving()) { presenter.showPanel(None); await(presenter.drained()) }
        )
      }

      // --- one frame of the palette moving: asked for until swapped, and until the GPU has finished it
      def motionFrames(label: String, limited: Boolean): Unit =
        SkiaGlPresenter.finishMotionPresents.set(limited)
        val image = ownPicture()
        val whole = device(at)
        val timed =
          (0 until 9).toVector.flatMap(_ => AnimSpikeMotion.poses(AnimSpikeMotion.motions.head, 144)).map { next =>
            val t0 = System.nanoTime()
            presenter.showPanel(
              Some(
                MovingPanel(
                  image,
                  Rect.Companion.makeXYWH(
                    whole.getLeft.toFloat,
                    (whole.getTop + next.dy * scale).toFloat,
                    whole.getWidth.toFloat,
                    whole.getHeight.toFloat
                  ),
                  next.alpha
                )
              )
            )
            await(presenter.drained())
            val swapped = (System.nanoTime() - t0) / 1e6
            await(presenter.gpuFinished())
            (swapped, (System.nanoTime() - t0) / 1e6)
          }
        presenter.showPanel(None)
        await(presenter.drained())
        report(s"motion_frame.$label.to_swap", timed.map(_._1))
        report(s"motion_frame.$label.to_gpu_finished", timed.map(_._2))
      if !typingOnly then
        motionFrames("no_limit", limited = false)
        motionFrames("motion_only", limited = true)
      SkiaGlPresenter.finishMotionPresents.set(false)

      // --- a key typed in the document while the palette fades away, against the same key with nothing moving
      presenter.showPanel(None)
      val _        = after(com.serenity.keystroke.events.ModalDismiss)
      val picture2 = ownPicture()
      frames.render(state, Damage.Everything)
      shownNow()
      val waiting = AtomicReference(Option.empty[Promise[Long]])
      presenter.onRendered(() => waiting.getAndSet(None).foreach(_.success(System.nanoTime())))
      def leaving(hz: Int) = AnimSpikeMotion.poses(AnimSpikeMotion.motions(2), hz)
      val random           = scala.util.Random(5)
      val typing = SkiaGlFrameBenchmarks.Renderer(
        metrics,
        grid,
        render =>
          val shown = Promise[Long]()
          await(presenter.draw(settings) { surface =>
            render(surface); surface.flush(); waiting.set(Some(shown))
          })
            .fold(reason => sys.error(reason), identity)
          presenter.requestPresent()
          val _ = await(shown.future)
        ,
        caches
      )
      typing.render(state, Damage.Everything)
      // What the fade shows: nothing outside the panel's own area may change, and the page must be back at the end.
      val whole = device(at)
      val points2 =
        (for y <- 5 until height * scale by 23 * scale; x <- 5 until width * scale by 19 * scale yield (x, y)).toVector
      def inPanel(x: Int, y: Int): Boolean =
        x >= whole.getLeft - 2 && x < whole.getRight + 2 && y >= whole.getTop - 2 && y < whole.getBottom + 9 * scale
      def posed(next: AnimSpikeMotion.Pose): MovingPanel =
        MovingPanel(
          picture2,
          Rect.Companion.makeXYWH(
            whole.getLeft.toFloat,
            (whole.getTop + next.dy * scale).toFloat,
            whole.getWidth.toFloat,
            whole.getHeight.toFloat
          ),
          next.alpha
        )
      def onScreen(): Unit =
        val page = shown()
        seen.all.set(Vector.empty)
        seen.on.set(true)
        leaving(144).foreach { next =>
          presenter.showPanel(Some(posed(next))); await(presenter.drained())
        }
        presenter.showPanel(None)
        await(presenter.drained())
        seen.on.set(false)
        val frames = seen.all.getAndSet(Vector.empty)
        def differing(frame: Vector[Vector[Int]], inside: Boolean): Int =
          points2.indices.count(n => inPanel(points2(n)._1, points2(n)._2) == inside && frame(n) != page(n))
        println(
          s"fade_on_screen.${scale}x swaps=${frames.size} outside_panel=${frames.map(differing(_, inside = false)).max} " +
            s"inside_panel=${frames.map(differing(_, inside = true)).mkString(",")} at_end=${frames.last.zip(page).count(_ != _)}"
        )
      onScreen()

      final case class Timed(ms: Double, duringFade: Boolean, swaps: Int, late: Int)

      /** A key drawn as soon as the editor has it. What the editor does after it, such as waiting to check the text, is
        * let finish once the key has been timed.
        */
      def key(moving: Boolean, hz: Int): Timed =
        val swapTimes = AtomicReference(Vector.empty[Long])
        val over      = AtomicReference(Long.MaxValue)
        presenter.onRendered { () =>
          val now = System.nanoTime()
          swapTimes.updateAndGet(_ :+ now)
          waiting.getAndSet(None).foreach(_.success(now))
        }
        val animator = new Thread(() =>
          val start = System.nanoTime()
          leaving(hz).zipWithIndex.foreach { (next, n) =>
            val due = start + ((n + 1) * 1e9 / hz).toLong
            java.util.concurrent.locks.LockSupport.parkNanos(due - System.nanoTime())
            presenter.showPanel(Some(posed(next)))
          }
          presenter.showPanel(None)
          over.set(System.nanoTime())
        )
        val wait = 15L + random.nextInt(140)
        if moving then animator.start()
        Thread.sleep(wait)
        val before = state
        manager.applyEvent(com.serenity.keystroke.events.InsertChar(('a' + random.nextInt(26)).toChar)).unsafeRunSync()
        val typed  = state
        val damage = DamageProducer.forTransition(before, typed)
        val t0     = System.nanoTime()
        typing.render(typed, damage)
        val t1 = System.nanoTime()
        if moving then animator.join()
        await(presenter.drained())
        val swaps = swapTimes.get
        val late  = swaps.zip(swaps.drop(1)).count((earlier, later) => later - earlier > 1.5e9 / hz)
        manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
        val settled = state
        typing.render(settled, DamageProducer.forTransition(typed, settled))
        Thread.sleep(20)
        Timed((t1 - t0) / 1e6, moving && t1 < over.get, swaps.size, if moving then late else 0)

      enum Pacing(val label: String, val each: Boolean, val motion: Boolean):
        case NoLimit    extends Pacing("no_limit", false, false)
        case Every      extends Pacing("every", true, false)
        case MotionOnly extends Pacing("motion_only", false, true)
      def under(pacing: Pacing)(moving: Boolean, hz: Int): Timed =
        SkiaGlPresenter.finishEachPresent.set(pacing.each)
        SkiaGlPresenter.finishMotionPresents.set(pacing.motion)
        key(moving, hz)
      val rates = sys.props.getOrElse("serenity.spike.rates", "144,60").split(',').toList.map(_.toInt)
      val kinds = for hz <- rates; pacing <- Pacing.values.toList; moving <- List(false, true)
      yield (hz, pacing, moving)
      val rounds = sys.props.getOrElse("serenity.spike.pairs", "90").toInt
      // Every kind of key once a round, in an order of its own each round, after a few rounds that are not counted.
      def round(): Vector[((Int, Pacing, Boolean), Timed)] =
        random.shuffle(kinds).toVector.map { case kind @ (hz, pacing, moving) => kind -> under(pacing)(moving, hz) }
      (1 to (rounds / 5).max(2)).foreach(_ => round())
      val keys = (1 to rounds).toVector.flatMap(_ => round())
      for (hz, pacing, moving) <- kinds do
        val of = keys.collect { case ((`hz`, `pacing`, `moving`), timed) => timed }
        val ms = of.map(_.ms).sorted
        val counts =
          if moving then
            f" during_fade=${of.count(_.duringFade)} late_frames=${of.map(_.late).sum} of ${of.map(_.swaps).sum} swaps"
          else ""
        println(
          f"typing.fade_$hz.${pacing.label}.${if moving then "moving" else "still"}.${scale}x n=${ms.size} p50=${ms(ms.size / 2)}%.2f ms p95=${ms(ms.size * 95 / 100)}%.2f ms max=${ms.last}%.2f ms$counts"
        )
      seen.all.set(Vector.empty)
      val drawn = shown()
      typing.render(state, Damage.Everything)
      val redrawn = shown()
      println(
        s"after_typing.${scale}x ${drawn.zip(redrawn).count(_ != _)} of ${drawn.size} sampled pixels differ from a page drawn whole"
      )
      SkiaGlPresenter.finishMotionPresents.set(false)
      SkiaGlPresenter.finishEachPresent.set(false)

  def main(args: Array[String]): Unit =
    import cats.effect.unsafe.implicits.global
    val sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)).fold(e => sys.error(e.describe), identity)
    sys.props.getOrElse("serenity.spike.scales", "1,2").split(',').toList.map(_.toInt).foreach { scale =>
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
            window.renderer.flatMap(name => IO.println(s"gl_renderer $name ${scale}x")) >>
              sys.props
                .get("serenity.spike.swap")
                .fold(IO.unit)(interval =>
                  window
                    .onSdlThread(_.glSetSwapInterval(interval.toInt))
                    .flatMap(set => IO.println(s"swap_interval $interval $set"))
                ) >>
              SkiaGlPresenter.open(window, seen.read).use {
                case Left(error)      => IO.println(s"no presenter: ${error.describe}")
                case Right(presenter) => IO.blocking(run(presenter, seen, scale))
              }
        }
        .unsafeRunSync()
    }
