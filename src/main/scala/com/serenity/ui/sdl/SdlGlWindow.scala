package com.serenity.ui.sdl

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
    context: SdlGlContext,
    calls: GlCalls,
    loop: SdlEventLoop,
    private[sdl] val hub: SdlEventHub,
    val vsync: Boolean,
    /** Resolved at open from what was asked and the renderer. */
    val threading: RenderThreading,
    /** [[renderer]], read once at open, while the context was current on the SDL thread. */
    private[sdl] val rendererName: String,
    /** Opened without the window manager's border, for a title bar the application draws. */
    val borderless: Boolean
):

  /** Runs `use` on the SDL thread, the only thread that may call SDL or GL for this window. */
  def onSdlThread[A](use: Sdl => A): IO[A] = IO(use(sdl)).evalOn(loop)

  /** Queues `use` for the SDL thread and returns at once. Tasks run in the order they were posted, whichever thread
    * posts them, which an `IO` started from another thread does not promise. A task that throws is reported and the
    * ones behind it still run.
    */
  def post(use: Sdl => Unit): Unit =
    loop.execute(() => use(sdl))

  /** Hands the window's GL context to a thread of its own for as long as the resource is held, then back to the SDL
    * thread, so that window calls made in the meantime need not wait on a frame (#2380). While it is held, GL calls
    * belong on that thread: [[clear]] and [[swap]] are for a window that has not handed its context over. With
    * [[RenderThreading.Shared]] the thread is the SDL thread itself and nothing is handed over.
    */
  def renderThread: Resource[IO, Either[SdlError, SdlGlThread]] =
    threading match
      case RenderThreading.Shared   => Resource.pure(Right(new SdlGlThread(sdl, handle, loop)))
      case RenderThreading.Separate => separateRenderThread

  private def separateRenderThread: Resource[IO, Either[SdlError, SdlGlThread]] =
    for
      gl <- SdlEventLoop.resource("serenity-gl")
      handed <- Resource.make(handOver(gl))(
        _.fold(_ => IO.unit, _ => IO(sdl.glReleaseCurrent(handle)).evalOn(gl) *> onSdlThread(takeBack).void)
      )
    yield handed.as(new SdlGlThread(sdl, handle, gl))

  private def handOver(gl: SdlEventLoop): IO[Either[SdlError, Unit]] =
    onSdlThread(_.glReleaseCurrent(handle)).flatMap(
      _.flatTraverse(_ =>
        IO(sdl.glMakeCurrent(handle, context)).evalOn(gl).flatTap(made => onSdlThread(takeBack).whenA(made.isLeft))
      )
    )

  private def takeBack(sdl: Sdl): Either[SdlError, Unit] = sdl.glMakeCurrent(handle, context)

  /** Queues committed text as an input method would, from the calling thread: SDL's event queue takes events from any
    * thread, so this returns without waiting for the SDL thread, and text sent while it is busy waits in the queue as
    * real input does.
    */
  def pushText(text: String): IO[Unit] = IO(sdl.pushText(text)).flatMap(raised)

  /** Queues a key press or release as the keyboard would, from the calling thread, as [[pushText]] does. */
  def pushKey(down: Boolean, key: Int, modifiers: Int): IO[Unit] =
    IO(sdl.pushKey(down, key, modifiers)).flatMap(raised)

  private def raised(pushed: Either[SdlError, Unit]): IO[Unit] =
    pushed.leftMap(error => new IllegalStateException(error.describe)).liftTo[IO]

  /** SDL's last error on the calling thread. */
  private[sdl] def lastError: String = sdl.lastError

  private[sdl] def dialogCallback: SdlDialogCallback = sdl.dialogCallback

  /** SDL's clock, the one its events are stamped on; any thread may read it. */
  def clockNanos: Long = sdl.ticksNanos

  /** What the SDL thread is doing now, read without waiting for it. */
  def threadState: String = loop.describe

  /** Completes once the window has been asked to close. */
  def awaitClose: IO[Unit] = hub.awaitClose

  def pixelSize: IO[(Int, Int)] = hub.state.map(current => (current.pixelWidth, current.pixelHeight))

  /** [[pixelSize]] as the last event left it, read without waiting; any thread may read it. */
  def pixelSizeNow: (Int, Int) =
    val current = hub.stateNow
    (current.pixelWidth, current.pixelHeight)

  /** The scale the display asked for (1.5 stays 1.5). */
  def deviceScale: IO[Double] = hub.state.map(_.scale)

  /** The pixel size to lay out for after a resize or a scale change, once, until the next one. */
  def takeResize: IO[Option[(Int, Int)]] = hub.takeResize

  /** Every event SDL reports for this window, in order, each with its own timestamp. For one reader; see
    * [[SdlEventHub]] for what a reader that falls behind loses.
    */
  def events: Stream[IO, SdlEvent.Stamped] = hub.events

  /** What GL says it is drawing with: a GPU, or Mesa's llvmpipe. */
  def renderer: IO[String] = IO.pure(rendererName)

  def clear(red: Float, green: Float, blue: Float): IO[Unit] =
    onSdlThread(_ => calls.clear(red, green, blue, 1.0f))

  def swap: IO[Either[SdlError, Unit]] = onSdlThread(_.glSwapWindow(handle))

  def clearAndSwap(red: Float, green: Float, blue: Float): IO[Either[SdlError, Unit]] =
    clear(red, green, blue) *> swap

object SdlGlWindow:

  /** The size is in logical pixels. `swapInterval` 1 makes a swap wait for the display, 0 does not. */
  final case class Settings(
      title: String,
      width: Int,
      height: Int,
      videoDriver: Option[String],
      swapInterval: Int = 1,
      renderThreading: RenderThreading.Choice = RenderThreading.Choice.ForRenderer,
      borderless: Boolean = false
  )

  final private case class Native(
      window: SdlWindow,
      context: SdlGlContext,
      calls: GlCalls,
      vsync: Boolean,
      start: GlWindowState,
      renderer: String
  )

  /** A wait ends by itself this often, in case SDL ever misses a wake-up. */
  private val LongestWaitMillis = 1000

  private val WakeType = SdlLayouts.eventType("SDL_EVENT_USER")

  /** Opens the window, or says why SDL could not give it a GL context. Releasing destroys the context and the window
    * and shuts SDL down.
    */
  def open(sdl: Sdl, settings: Settings): Resource[IO, Either[SdlError, SdlGlWindow]] =
    for
      loop <- SdlEventLoop.resource("serenity-sdl")
      opened <- Resource.make(openNativeOn(sdl, settings, loop))(
        _.fold(_ => IO.unit, native => IO(close(sdl, native, loop)).evalOn(loop))
      )
      assembled <- Resource.eval(opened.traverse(assemble(sdl, loop, settings, _)))
      _         <- assembled.fold(_ => Resource.unit[IO], pump(loop, _))
    yield assembled

  private def openNativeOn(sdl: Sdl, settings: Settings, loop: SdlEventLoop): IO[Either[SdlError, Native]] =
    IO {
      val opened = openNative(sdl, settings)
      opened.foreach(native => loop.attach(eventsOf(sdl, native.window)))
      opened
    }.evalOn(loop)

  /** The context every window asks SDL for: GLES 3.0, RGBA8 with stencil, double-buffered. */
  private[sdl] def requestContext(sdl: Sdl): Either[SdlError, Unit] =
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
      val units = sdl.primaryDisplay
        .fold(WindowUnits.Logical)(display => WindowUnits.of(sdl.currentVideoDriver, display.contentScale.toDouble))
      val flags = SdlLayouts.WindowOpenGl | SdlLayouts.WindowResizable | SdlLayouts.WindowHighPixelDensity |
        (if settings.borderless then SdlLayouts.WindowBorderless else 0L)
      val created = for
        _ <- requestContext(sdl)
        window <- sdl.createWindow(
          settings.title,
          units.toWindow(settings.width),
          units.toWindow(settings.height),
          flags
        )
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
    yield Native(
      window,
      context,
      calls,
      vsync,
      GlWindowState(pixels._1, pixels._2, sdl.displayScale(window).toDouble),
      calls.renderer
    )

  private def close(sdl: Sdl, native: Native, loop: SdlEventLoop): Unit =
    loop.detach()
    sdl.glDestroyContext(native.context)
    sdl.destroyWindow(native.window)
    sdl.quit()

  private def assemble(
    sdl: Sdl,
    loop: SdlEventLoop,
    settings: Settings,
    native: Native
  ): IO[SdlGlWindow] =
    SdlEventHub.create(native.start).map { hub =>
      new SdlGlWindow(
        sdl,
        native.window,
        native.context,
        native.calls,
        loop,
        hub,
        native.vsync,
        settings.renderThreading.resolve(native.renderer),
        native.renderer,
        settings.borderless
      )
    }

  /** Feeds SDL's events to the window's state until the resource is released. */
  private def pump(loop: SdlEventLoop, window: SdlGlWindow): Resource[IO, Unit] =
    SdlEventHub.pump(loop.nextBatch, window.hub).background.void

  private def eventsOf(sdl: Sdl, handle: SdlWindow): SdlEventLoop.Source = new SdlEventLoop.Source:
    def next(mayWait: Boolean): SdlEventLoop.Batch = eventsNow(sdl, handle, mayWait)
    def wake(): Unit                               = sdl.pushWake(): Unit

  private def eventsNow(sdl: Sdl, handle: SdlWindow, mayWait: Boolean): SdlEventLoop.Batch =
    val first = if mayWait then sdl.waitStamped(LongestWaitMillis) else sdl.pollStamped()
    val rest  = Iterator.continually(sdl.pollStamped()).map(_.toOption.flatten).takeWhile(_.isDefined).flatten
    val events =
      (first.toOption.flatten.iterator ++ rest).filterNot(_.event == SdlEvent.Unknown(WakeType)).toList
    val rescaled = events.exists {
      case SdlEvent.Stamped(SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, _, _), _) => true
      case _                                                                                   => false
    }
    SdlEventLoop.Batch(events, if rescaled then sdl.displayScale(handle).toDouble else 0.0)
