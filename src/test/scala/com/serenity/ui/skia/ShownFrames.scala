package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}

import cats.effect.IO
import com.serenity.ui.renderer.{DeviceArea, RenderSurface}
import com.serenity.ui.sdl.{GlProbe, RotatedBuffers, Sdl, SdlGlWindow, SdlWindow, WindowBuffers}

/** Runs one script of frames on a window twice for every number of buffers a compositor may hand out in turn: once told
  * nothing of the buffers, so that every present copies the whole frame, and once told their ages. Each swap has to
  * show the same pixels.
  */
trait ShownFrames extends SkiaGlWindowFixture:

  /** A presenter for the script to drive, one present at a time. */
  final protected class Window(val presenter: SkiaGlPresenter, recycle: () => Unit, val pixels: (Int, Int)):

    def draw(settings: GlFrameSettings)(render: RenderSurface => Unit): Either[String, Unit] =
      await(presenter.draw(settings)(render))

    def present(): Unit =
      presenter.requestPresent()
      settle()

    def settle(): Unit = await(presenter.drained())

    def recycleBuffers(): Unit =
      presenter.afterQueued(recycle)
      settle()

  /** What each swap showed, and what it said had changed. */
  final protected case class Run(shown: Vector[Array[Byte]], changes: Vector[Option[List[DeviceArea]]])

  protected def await[A](future: Future[A]): A = Await.result(future, 60.seconds)

  protected def run(count: Int, tellsAge: Boolean, width: Int, height: Int)(script: Window => Unit): Run =
    val made = new AtomicReference(Option.empty[RotatedBuffers])
    def rotated(sdl: Sdl, window: SdlWindow): WindowBuffers =
      val buffers = RotatedBuffers(sdl, window, count, width, height, tellsAge)
      made.set(Some(buffers))
      buffers
    val shown =
      shownOn("offscreen", rotated, () => made.get.foreach(_.recycle()), width, height, _ => IO.pure((width, height)))(
        script
      )
    Run(shown, made.get.fold(Vector.empty)(_.changes))

  /** What each swap of `script` showed on a `width` by `height` window of `driver` with `buffers`, reading the whole of
    * the window at the size `sized` finds it has: a tiling compositor gives the window a size of its own.
    */
  protected def shownOn(
    driver: String,
    buffers: (Sdl, SdlWindow) => WindowBuffers,
    recycle: () => Unit,
    width: Int,
    height: Int,
    sized: SdlGlWindow => IO[(Int, Int)]
  )(script: Window => Unit): Vector[Array[Byte]] =
    val shown = new AtomicReference(Vector.empty[Array[Byte]])
    onWindowOf(width, height, driver) { window =>
      sized(window).flatMap { (shownWidth, shownHeight) =>
        def read(sdl: Sdl): Unit =
          val _ = shown.updateAndGet(_ :+ new GlProbe(sdl).pixels(shownWidth, shownHeight))
        SkiaGlPresenter
          .open(window, read, buffers = buffers)
          .use {
            case Right(presenter) =>
              IO.blocking {
                script(Window(presenter, recycle, (shownWidth, shownHeight)))
                await(presenter.drained())
                shown.get
              }
            case Left(error) => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
          }
      }
    }

  /** Every swap of `partial` that showed other pixels than the same swap of `full`. */
  protected def differences(
    full: Vector[Array[Byte]],
    partial: Vector[Array[Byte]],
    width: Int,
    height: Int
  ): Vector[String] =
    full.zip(partial).zipWithIndex.flatMap {
      case ((expected, got), swap) =>
        if java.util.Arrays.equals(expected, got) then None
        else
          val wrong =
            (0 until width * height).filter(i => (0 until 4).exists(b => expected(i * 4 + b) != got(i * 4 + b)))
          wrong.headOption.map { first =>
            val columns = wrong.map(_ % width)
            val rows    = wrong.map(height - 1 - _ / width)
            s"swap $swap: ${wrong.size} pixels differ, in x ${columns.min}-${columns.max}, y ${rows.min}-${rows.max}; " +
              s"shown ${got.slice(first * 4, first * 4 + 4).map(_ & 0xff).mkString(",")}, " +
              s"expected ${expected.slice(first * 4, first * 4 + 4).map(_ & 0xff).mkString(",")}"
          }
    }

  protected def areaOf(change: Option[List[DeviceArea]], whole: Int): Int =
    change.fold(whole)(_.map(area => area.width * area.height).sum)
