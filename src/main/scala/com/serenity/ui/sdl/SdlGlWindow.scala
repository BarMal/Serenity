package com.serenity.ui.sdl

import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.ExecutionContext
import scala.concurrent.duration.*

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import fs2.Stream

/** A window whose frames are drawn with GL: SDL makes the window and an EGL context for it, and every SDL and GL call
  * runs on one dedicated thread, the one the context is current on (#2380). Nothing is drawn with a renderer yet; the
  * window can clear to a colour and swap, which is what shows the context works, and it follows its own size, scale and
  * close request from SDL's events.
  *
  * Where SDL cannot make a context (a driver without GL, no EGL on the machine) [[SdlGlWindow.open]] gives SDL's reason
  * as a `Left` and leaves nothing behind, so the caller can choose [[PresentPath.RasterFallback]].
  */
final class SdlGlWindow private (
    sdl: Sdl,
    val handle: SdlWindow,
    calls: GlCalls,
    thread: SdlGlWindow.SdlThread,
    private[sdl] val hub: SdlEventHub,
    val vsync: Boolean
):

  /** Runs `use` on the SDL thread, the only thread that may call SDL or GL for this window. */
  def onSdlThread[A](use: Sdl => A): IO[A] = IO(use(sdl)).evalOn(thread.executor)

  /** Queues `use` for the SDL thread and returns at once. Tasks run in the order they were posted, whichever thread
    * posts them, which an `IO` started from another thread does not promise. A task that throws is reported to the
    * execution context and the ones behind it still run: the thread has to survive, since SDL's video calls belong to
    * the one that initialised it.
    */
  def post(use: Sdl => Unit): Unit =
    thread.executor.execute { () =>
      try use(sdl)
      catch case failure: Exception => thread.executor.reportFailure(failure)
    }

  /** SDL's clock, the one its events are stamped on; any thread may read it. */
  def clockNanos: Long = sdl.ticksNanos

  /** What the SDL thread is doing now, read without waiting for it. */
  def threadState: String = thread.describe

  /** Completes once the window has been asked to close. */
  def awaitClose: IO[Unit] = hub.awaitClose

  def pixelSize: IO[(Int, Int)] = hub.state.map(current => (current.pixelWidth, current.pixelHeight))

  /** The scale the display asked for (1.5 stays 1.5). */
  def deviceScale: IO[Double] = hub.state.map(_.scale)

  /** The pixel size to lay out for after a resize or a scale change, once, until the next one. */
  def takeResize: IO[Option[(Int, Int)]] = hub.takeResize

  /** Every event SDL reports for this window, in order, each with its own timestamp. For one reader; see
    * [[SdlEventHub]] for what a reader that falls behind loses.
    */
  def events: Stream[IO, SdlEvent.Stamped] = hub.events

  /** What GL says it is drawing with: a GPU, or Mesa's llvmpipe. */
  def renderer: IO[String] = onSdlThread(_ => rendererName)

  /** [[renderer]] for a caller already on the SDL thread. */
  private[sdl] def rendererName: String = calls.renderer

  def clear(red: Float, green: Float, blue: Float): IO[Unit] =
    onSdlThread(_ => calls.clear(red, green, blue, 1.0f))

  def swap: IO[Either[SdlError, Unit]] = onSdlThread(_.glSwapWindow(handle))

  def clearAndSwap(red: Float, green: Float, blue: Float): IO[Either[SdlError, Unit]] =
    clear(red, green, blue) *> swap

object SdlGlWindow:

  /** `swapInterval` 1 makes a swap wait for the display, 0 does not. */
  final case class Settings(title: String, width: Int, height: Int, videoDriver: Option[String], swapInterval: Int = 1)

  final private case class Native(
      window: SdlWindow,
      context: SdlGlContext,
      calls: GlCalls,
      vsync: Boolean,
      start: GlWindowState
  )

  private val PumpInterval = 4.millis
  private val ThreadName   = "serenity-sdl"

  final private class SdlThread(val executor: ExecutionContext, running: AtomicReference[Option[Thread]]):

    def describe: String =
      running.get.fold(s"$ThreadName not started") { thread =>
        val at = thread.getStackTrace.headOption.fold("")(frame => s" at $frame")
        s"$ThreadName ${thread.getState}$at"
      }

  /** Opens the window, or says why SDL could not give it a GL context. Releasing destroys the context and the window
    * and shuts SDL down.
    */
  def open(sdl: Sdl, settings: Settings): Resource[IO, Either[SdlError, SdlGlWindow]] =
    for
      thread <- sdlThread
      executor = thread.executor
      opened <- Resource.make(openNativeOn(sdl, settings, executor))(
        _.fold(_ => IO.unit, native => IO(close(sdl, native)).evalOn(executor))
      )
      assembled <- Resource.eval(opened.traverse(assemble(sdl, thread, _)))
      _         <- assembled.fold(_ => Resource.unit[IO], pump(sdl, executor, _))
    yield assembled

  private def sdlThread: Resource[IO, SdlThread] =
    Resource.eval(IO(new AtomicReference(Option.empty[Thread]))).flatMap { running =>
      Resource
        .make(IO(Executors.newSingleThreadExecutor { runnable =>
          // Daemon so a window that was never released cannot keep the JVM alive.
          val thread = new Thread(runnable, ThreadName)
          thread.setDaemon(true)
          running.set(Some(thread))
          thread
        }))(executor => IO(executor.shutdown()))
        .map(executor => new SdlThread(ExecutionContext.fromExecutorService(executor), running))
    }

  private def openNativeOn(sdl: Sdl, settings: Settings, executor: ExecutionContext): IO[Either[SdlError, Native]] =
    IO(openNative(sdl, settings)).evalOn(executor)

  private def requestContext(sdl: Sdl): Either[SdlError, Unit] =
    List(
      SdlLayouts.GlAttribute.RedSize             -> 8,
      SdlLayouts.GlAttribute.GreenSize           -> 8,
      SdlLayouts.GlAttribute.BlueSize            -> 8,
      SdlLayouts.GlAttribute.AlphaSize           -> 8,
      SdlLayouts.GlAttribute.StencilSize         -> 8,
      SdlLayouts.GlAttribute.DoubleBuffer        -> 1,
      SdlLayouts.GlAttribute.ContextProfileMask  -> SdlLayouts.GlProfileEs,
      SdlLayouts.GlAttribute.ContextMajorVersion -> 3,
      SdlLayouts.GlAttribute.ContextMinorVersion -> 0
    ).traverse_((attribute, value) => sdl.glSetAttribute(attribute, value))

  /** Everything up to a current context, on the SDL thread; undoes what it did when a step fails. */
  private def openNative(sdl: Sdl, settings: Settings): Either[SdlError, Native] =
    sdl.init(settings.videoDriver).flatMap { _ =>
      val flags = SdlLayouts.WindowOpenGl | SdlLayouts.WindowResizable | SdlLayouts.WindowHighPixelDensity
      val created = for
        _      <- requestContext(sdl)
        window <- sdl.createWindow(settings.title, settings.width, settings.height, flags)
        context <- sdl.glCreateContext(window).leftMap { failure =>
          sdl.destroyWindow(window)
          failure
        }
        ready <- makeCurrent(sdl, window, context, settings.swapInterval).leftMap { failure =>
          sdl.glDestroyContext(context)
          sdl.destroyWindow(window)
          failure
        }
      yield ready
      created.left.foreach(_ => sdl.quit())
      created
    }

  private def makeCurrent(
    sdl: Sdl,
    window: SdlWindow,
    context: SdlGlContext,
    swapInterval: Int
  ): Either[SdlError, Native] =
    for
      _      <- sdl.glMakeCurrent(window, context)
      _      <- sdl.startTextInput(window)
      calls  <- GlCalls.load(sdl)
      pixels <- sdl.windowSizeInPixels(window)
      vsync = sdl.glSetSwapInterval(swapInterval).isRight && swapInterval != 0
    yield Native(window, context, calls, vsync, GlWindowState(pixels._1, pixels._2, sdl.displayScale(window).toDouble))

  private def close(sdl: Sdl, native: Native): Unit =
    sdl.glDestroyContext(native.context)
    sdl.destroyWindow(native.window)
    sdl.quit()

  private def assemble(sdl: Sdl, thread: SdlThread, native: Native): IO[SdlGlWindow] =
    SdlEventHub.create(native.start).map { hub =>
      new SdlGlWindow(sdl, native.window, native.calls, thread, hub, native.vsync)
    }

  /** Feeds SDL's events to the window's state until the resource is released. */
  private def pump(sdl: Sdl, executor: ExecutionContext, window: SdlGlWindow): Resource[IO, Unit] =
    SdlEventHub.pump(IO(drain(sdl, window.handle)).evalOn(executor), window.hub, PumpInterval).background.void

  private def drain(sdl: Sdl, handle: SdlWindow): (List[SdlEvent.Stamped], Double) =
    val events = Iterator.continually(sdl.pollStamped()).map(_.toOption.flatten).takeWhile(_.isDefined).flatten.toList
    val rescaled = events.exists {
      case SdlEvent.Stamped(SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, _, _), _) => true
      case _                                                                                   => false
    }
    (events, if rescaled then sdl.displayScale(handle).toDouble else 0.0)
