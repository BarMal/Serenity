package com.serenity.ui.sdl

import java.lang.foreign.{Arena, MemorySegment, ValueLayout}
import java.lang.invoke.MethodHandle
import java.nio.file.Path

import cats.syntax.all.*

/** SDL3 through the Java foreign-function API, without a binding library (#2380). It covers what a window needs: video,
  * the window's software surface, events, text input, cursors and the clipboard.
  *
  * SDL wants every video call on one thread, the one that called [[init]]; nothing here locks. Calls report failure as
  * an [[SdlError]] carrying SDL's own error text.
  */
final class Sdl private (
    val source: SdlLibrary.Source,
    handles: Map[SdlFunction, MethodHandle],
    arena: Arena
):
  import SdlFunction.*

  private val eventBuffer: MemorySegment = arena.allocate(SdlLayouts.EventSize, 8)

  /** What every file dialog of this library answers through; see [[SdlDialogCallback.in]]. */
  private[sdl] lazy val dialogCallback: SdlDialogCallback = SdlDialogCallback.in(arena)

  private def handle(function: SdlFunction): MethodHandle = handles(function)

  private def errorText: String =
    SdlEvent.cString(handle(GetError).invokeExact(): MemorySegment)

  /** SDL's last error on the calling thread; SDL keeps one per thread, so any thread may ask. */
  private[sdl] def lastError: String = errorText

  private def failed(function: SdlFunction): SdlError = SdlError.Call(function.symbol, errorText)

  /** Runs `call` and turns `false` into SDL's error. */
  private def checked(function: SdlFunction)(call: => Boolean): Either[SdlError, Unit] =
    if call then Right(()) else Left(failed(function))

  /** Runs `use` on a scratch area that is freed when it returns. */
  private def scratch[A](use: Arena => A): A =
    val area = Arena.ofConfined()
    try use(area)
    finally area.close()

  def version: Int = handle(GetVersion).invokeExact(): Int

  /** Starts the video subsystem, on `videoDriver` when given (`wayland`, `dummy`, ...) and on SDL's choice otherwise.
    */
  def init(videoDriver: Option[String]): Either[SdlError, Unit] =
    Sdl
      .initHints(videoDriver)
      .traverse_((name, value) => setHint(name, value))
      .flatMap(_ => checked(Init)(handle(Init).invokeExact(SdlLayouts.InitVideo): Boolean))

  private[sdl] def setHint(name: String, value: String): Either[SdlError, Unit] =
    scratch(area =>
      checked(SetHint)(handle(SetHint).invokeExact(area.allocateFrom(name), area.allocateFrom(value)): Boolean)
    )

  def quit(): Unit = handle(Quit).invokeExact(): Unit

  /** The video drivers this build of SDL offers, whether or not the machine can use them. */
  def videoDrivers: List[String] =
    val count = handle(GetNumVideoDrivers).invokeExact(): Int
    List.tabulate(count) { index =>
      val name = handle(GetVideoDriver).invokeExact(index): MemorySegment
      SdlEvent.cString(name)
    }

  def currentVideoDriver: Option[String] =
    val name = handle(GetCurrentVideoDriver).invokeExact(): MemorySegment
    Option.when(name.address() != 0L)(SdlEvent.cString(name))

  // ---- windows ----

  def createWindow(title: String, width: Int, height: Int, flags: Long): Either[SdlError, SdlWindow] =
    scratch { area =>
      val window = handle(CreateWindow).invokeExact(area.allocateFrom(title), width, height, flags): MemorySegment
      Either.cond(window.address() != 0L, SdlWindow(window), failed(CreateWindow))
    }

  def destroyWindow(window: SdlWindow): Unit = handle(DestroyWindow).invokeExact(window.handle): Unit

  def showWindow(window: SdlWindow): Either[SdlError, Unit] =
    checked(ShowWindow)(handle(ShowWindow).invokeExact(window.handle): Boolean)

  def hideWindow(window: SdlWindow): Either[SdlError, Unit] =
    checked(HideWindow)(handle(HideWindow).invokeExact(window.handle): Boolean)

  def raiseWindow(window: SdlWindow): Either[SdlError, Unit] =
    checked(RaiseWindow)(handle(RaiseWindow).invokeExact(window.handle): Boolean)

  /** SDL's borderless full screen: no display mode is ever set, so the desktop's own mode is kept. Leaving puts back
    * the windowed position and size SDL kept. Some window systems answer later, with a full-screen event.
    */
  def setWindowFullscreen(window: SdlWindow, fullScreen: Boolean): Either[SdlError, Unit] =
    checked(SetWindowFullscreen)(handle(SetWindowFullscreen).invokeExact(window.handle, fullScreen): Boolean)

  def maximizeWindow(window: SdlWindow): Either[SdlError, Unit] =
    checked(MaximizeWindow)(handle(MaximizeWindow).invokeExact(window.handle): Boolean)

  def minimizeWindow(window: SdlWindow): Either[SdlError, Unit] =
    checked(MinimizeWindow)(handle(MinimizeWindow).invokeExact(window.handle): Boolean)

  def restoreWindow(window: SdlWindow): Either[SdlError, Unit] =
    checked(RestoreWindow)(handle(RestoreWindow).invokeExact(window.handle): Boolean)

  def setWindowTitle(window: SdlWindow, title: String): Either[SdlError, Unit] =
    scratch(area =>
      checked(SetWindowTitle)(handle(SetWindowTitle).invokeExact(window.handle, area.allocateFrom(title)): Boolean)
    )

  def setWindowSize(window: SdlWindow, width: Int, height: Int): Either[SdlError, Unit] =
    checked(SetWindowSize)(handle(SetWindowSize).invokeExact(window.handle, width, height): Boolean)

  def setWindowMinimumSize(window: SdlWindow, width: Int, height: Int): Either[SdlError, Unit] =
    checked(SetWindowMinimumSize)(handle(SetWindowMinimumSize).invokeExact(window.handle, width, height): Boolean)

  /** The window's size in its [[WindowUnits]]. */
  def windowSize(window: SdlWindow): Either[SdlError, (Int, Int)] =
    sizeOf(GetWindowSize, window)

  /** The window's size in the pixels of its surface: logical size times the scale the compositor asked for. */
  def windowSizeInPixels(window: SdlWindow): Either[SdlError, (Int, Int)] =
    sizeOf(GetWindowSizeInPixels, window)

  /** Where the window's own area is, in its [[WindowUnits]]; Wayland does not say, and SDL then gives where it last
    * asked to put it.
    */
  def windowPosition(window: SdlWindow): Either[SdlError, (Int, Int)] =
    sizeOf(GetWindowPosition, window)

  /** The frame around the window, in its [[WindowUnits]]. A driver that cannot say refuses. */
  def windowBorders(window: SdlWindow): Either[SdlError, WindowBorders] =
    scratch { area =>
      val sides             = area.allocate(ValueLayout.JAVA_INT, 4L)
      def side(index: Long) = sides.getAtIndex(ValueLayout.JAVA_INT, index)
      checked(GetWindowBordersSize)(
        handle(GetWindowBordersSize).invokeExact(
          window.handle,
          sides.asSlice(0L, 4L),
          sides.asSlice(4L, 4L),
          sides.asSlice(8L, 4L),
          sides.asSlice(12L, 4L)
        ): Boolean
      ).map(_ => WindowBorders(top = side(0L), left = side(1L), bottom = side(2L), right = side(3L)))
    }

  private def sizeOf(function: SdlFunction, window: SdlWindow): Either[SdlError, (Int, Int)] =
    scratch { area =>
      val width  = area.allocate(ValueLayout.JAVA_INT)
      val height = area.allocate(ValueLayout.JAVA_INT)
      checked(function)(handle(function).invokeExact(window.handle, width, height): Boolean)
        .map(_ => (width.get(ValueLayout.JAVA_INT, 0L), height.get(ValueLayout.JAVA_INT, 0L)))
    }

  /** Surface pixels for each of the window's [[WindowUnits]]. */
  def pixelDensity(window: SdlWindow): Float = handle(GetWindowPixelDensity).invokeExact(window.handle): Float

  /** The scale the compositor asked for (1.5 stays 1.5). */
  def displayScale(window: SdlWindow): Float = handle(GetWindowDisplayScale).invokeExact(window.handle): Float

  /** The refresh rate of the display the window is on, when SDL knows it. */
  def refreshRate(window: SdlWindow): Option[Float] =
    val display = handle(GetDisplayForWindow).invokeExact(window.handle): Int
    val mode    = handle(GetCurrentDisplayMode).invokeExact(display): MemorySegment
    Option
      .when(mode.address() != 0L)(
        mode
          .reinterpret(SdlLayouts.offset("SDL_DisplayMode.refresh_rate") + 4L)
          .get(ValueLayout.JAVA_FLOAT_UNALIGNED, SdlLayouts.offset("SDL_DisplayMode.refresh_rate"))
      )
      .filter(_ > 1f)

  /** The size of the display the window is on, in the [[WindowUnits]] windows are sized in. */
  def displaySize(window: SdlWindow): Option[(Int, Int)] =
    val display = handle(GetDisplayForWindow).invokeExact(window.handle): Int
    val mode    = handle(GetCurrentDisplayMode).invokeExact(display): MemorySegment
    Option.when(mode.address() != 0L) {
      val read = mode.reinterpret(SdlLayouts.offset("SDL_DisplayMode.h") + 4L)
      (
        read.get(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset("SDL_DisplayMode.w")),
        read.get(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset("SDL_DisplayMode.h"))
      )
    }

  /** The primary display, or `None` when there is none or SDL cannot say. Needs [[init]]. */
  def primaryDisplay: Option[SdlDisplay] =
    val display = handle(GetPrimaryDisplay).invokeExact(): Int
    Option.when(display != 0)(display).flatMap { id =>
      (rectOf(GetDisplayBounds, id), rectOf(GetDisplayUsableBounds, id)).mapN { (bounds, usable) =>
        val mode = handle(GetCurrentDisplayMode).invokeExact(id): MemorySegment
        val refresh = Option
          .when(mode.address() != 0L)(
            mode
              .reinterpret(SdlLayouts.offset("SDL_DisplayMode.refresh_rate") + 4L)
              .get(ValueLayout.JAVA_FLOAT_UNALIGNED, SdlLayouts.offset("SDL_DisplayMode.refresh_rate"))
          )
          .filter(_ > 1f)
        SdlDisplay(bounds, usable, handle(GetDisplayContentScale).invokeExact(id): Float, refresh)
      }
    }

  private def rectOf(function: SdlFunction, display: Int): Option[SdlRect] =
    scratch { area =>
      val rect = area.allocate(SdlLayouts.RectSize, 4)
      Option.when(handle(function).invokeExact(display, rect): Boolean) {
        def int(field: String): Int = rect.get(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset(field))
        SdlRect(int("SDL_Rect.x"), int("SDL_Rect.y"), int("SDL_Rect.w"), int("SDL_Rect.h"))
      }
    }

  // ---- message boxes ----

  /** Shows an error box with `buttons`, left to right, and waits until it is closed: the index of the button chosen, or
    * `None` when it was closed without one. Return and Escape both choose `default`. SDL can show one before [[init]]
    * and from any thread, through the desktop's own dialog tool where it has no window system of its own.
    */
  def showErrorBox(title: String, message: String, buttons: List[String], default: Int): Either[SdlError, Option[Int]] =
    scratch { area =>
      val buttonData = area.allocate(SdlLayouts.MessageBoxButtonSize * buttons.size.max(1), 8)
      buttons.zipWithIndex.foreach { (text, index) =>
        val base = index * SdlLayouts.MessageBoxButtonSize
        val flags =
          if index == default then SdlLayouts.MessageBoxReturnDefault | SdlLayouts.MessageBoxEscapeDefault else 0
        buttonData.set(
          ValueLayout.JAVA_INT_UNALIGNED,
          base + SdlLayouts.offset("SDL_MessageBoxButtonData.flags"),
          flags
        )
        buttonData.set(
          ValueLayout.JAVA_INT_UNALIGNED,
          base + SdlLayouts.offset("SDL_MessageBoxButtonData.buttonID"),
          index
        )
        buttonData.set(
          ValueLayout.ADDRESS_UNALIGNED,
          base + SdlLayouts.offset("SDL_MessageBoxButtonData.text"),
          area.allocateFrom(text)
        )
      }
      val data                      = area.allocate(SdlLayouts.MessageBoxSize, 8)
      def field(name: String): Long = SdlLayouts.offset(s"SDL_MessageBoxData.$name")
      data.set(ValueLayout.JAVA_INT_UNALIGNED, field("flags"), SdlLayouts.MessageBoxError)
      data.set(ValueLayout.ADDRESS_UNALIGNED, field("window"), MemorySegment.NULL)
      data.set(ValueLayout.ADDRESS_UNALIGNED, field("title"), area.allocateFrom(title))
      data.set(ValueLayout.ADDRESS_UNALIGNED, field("message"), area.allocateFrom(message))
      data.set(ValueLayout.JAVA_INT_UNALIGNED, field("numbuttons"), buttons.size)
      data.set(ValueLayout.ADDRESS_UNALIGNED, field("buttons"), buttonData)
      data.set(ValueLayout.ADDRESS_UNALIGNED, field("colorScheme"), MemorySegment.NULL)
      val chosen = area.allocate(ValueLayout.JAVA_INT)
      chosen.set(ValueLayout.JAVA_INT, 0L, -1)
      checked(ShowMessageBox)(handle(ShowMessageBox).invokeExact(data, chosen): Boolean)
        .map(_ => Option(chosen.get(ValueLayout.JAVA_INT, 0L)).filter(buttons.indices.contains))
    }

  // ---- the software surface ----

  def surface(window: SdlWindow): Either[SdlError, SdlSurface] =
    val pointer = handle(GetWindowSurface).invokeExact(window.handle): MemorySegment
    if pointer.address() == 0L then Left(failed(GetWindowSurface))
    else
      val struct                  = pointer.reinterpret(SdlLayouts.SurfaceSize)
      def int(field: String): Int = struct.get(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset(field))
      val pitch                   = int("SDL_Surface.pitch")
      val height                  = int("SDL_Surface.h")
      val pixels                  = struct.get(ValueLayout.ADDRESS_UNALIGNED, SdlLayouts.offset("SDL_Surface.pixels"))
      Right(
        SdlSurface(
          int("SDL_Surface.w"),
          height,
          pitch,
          int("SDL_Surface.format"),
          pixels.reinterpret(pitch.toLong * height)
        )
      )

  def updateSurface(window: SdlWindow): Either[SdlError, Unit] =
    checked(UpdateWindowSurface)(handle(UpdateWindowSurface).invokeExact(window.handle): Boolean)

  /** Presents the given rectangles of the surface. */
  def updateSurfaceRects(window: SdlWindow, rects: List[SdlRect]): Either[SdlError, Unit] =
    scratch { area =>
      val native = area.allocate(SdlLayouts.RectSize * rects.size.max(1), 4)
      rects.zipWithIndex.foreach { (rect, index) =>
        val base = index * SdlLayouts.RectSize
        native.set(ValueLayout.JAVA_INT_UNALIGNED, base + SdlLayouts.offset("SDL_Rect.x"), rect.x)
        native.set(ValueLayout.JAVA_INT_UNALIGNED, base + SdlLayouts.offset("SDL_Rect.y"), rect.y)
        native.set(ValueLayout.JAVA_INT_UNALIGNED, base + SdlLayouts.offset("SDL_Rect.w"), rect.width)
        native.set(ValueLayout.JAVA_INT_UNALIGNED, base + SdlLayouts.offset("SDL_Rect.h"), rect.height)
      }
      checked(UpdateWindowSurfaceRects)(
        handle(UpdateWindowSurfaceRects).invokeExact(window.handle, native, rects.size): Boolean
      )
    }

  /** 0 (`SdlLayouts.SurfaceVsyncDisabled`) to present at once, 1 to wait for the compositor's frame callback. */
  def setSurfaceVsync(window: SdlWindow, vsync: Int): Either[SdlError, Unit] =
    checked(SetWindowSurfaceVSync)(handle(SetWindowSurfaceVSync).invokeExact(window.handle, vsync): Boolean)

  // ---- OpenGL ----

  /** Sets an attribute the next window's context is created with: set them, then create the window. */
  def glSetAttribute(attribute: SdlLayouts.GlAttribute, value: Int): Either[SdlError, Unit] =
    checked(GlSetAttribute)(handle(GlSetAttribute).invokeExact(attribute.id, value): Boolean)

  /** A context for a window made with `SDL_WINDOW_OPENGL`; SDL's own text says why not, e.g. on a driver without GL. */
  def glCreateContext(window: SdlWindow): Either[SdlError, SdlGlContext] =
    val context = handle(GlCreateContext).invokeExact(window.handle): MemorySegment
    Either.cond(context.address() != 0L, SdlGlContext(context), failed(GlCreateContext))

  /** Makes `context` current on the calling thread. */
  def glMakeCurrent(window: SdlWindow, context: SdlGlContext): Either[SdlError, Unit] =
    checked(GlMakeCurrent)(handle(GlMakeCurrent).invokeExact(window.handle, context.handle): Boolean)

  /** Leaves no context current on the calling thread, so another thread can make the window's context current. */
  def glReleaseCurrent(window: SdlWindow): Either[SdlError, Unit] =
    checked(GlMakeCurrent)(handle(GlMakeCurrent).invokeExact(window.handle, MemorySegment.NULL): Boolean)

  def glDestroyContext(context: SdlGlContext): Unit =
    val _ = handle(GlDestroyContext).invokeExact(context.handle): Boolean

  /** 0 swaps at once, 1 waits for the display's refresh, -1 asks for late-swap tearing where the driver has it. */
  def glSetSwapInterval(interval: Int): Either[SdlError, Unit] =
    checked(GlSetSwapInterval)(handle(GlSetSwapInterval).invokeExact(interval): Boolean)

  /** Shows what was drawn since the last swap; with an interval of 1 it returns when the display is ready for more. */
  def glSwapWindow(window: SdlWindow): Either[SdlError, Unit] =
    checked(GlSwapWindow)(handle(GlSwapWindow).invokeExact(window.handle): Boolean)

  /** Whether the GL context current on the calling thread is an EGL one, the kind Skia's lookup is built for. */
  def eglCurrent: Boolean = (handle(EglGetCurrentDisplay).invokeExact(): MemorySegment).address() != 0L

  /** The address of a GL function of the current context, by name. An EGL implementation may answer for a name it does
    * not know, so a name that is not a GL function can still come back with an address.
    */
  def glProcAddress(name: String): Option[MemorySegment] =
    scratch { area =>
      val address = handle(GlGetProcAddress).invokeExact(area.allocateFrom(name)): MemorySegment
      Option.when(address.address() != 0L)(address)
    }

  // ---- events ----

  def pollEvent(): Either[SdlError, Option[SdlEvent]] = pollStamped().map(_.map(_.event))

  def pollStamped(): Either[SdlError, Option[SdlEvent.Stamped]] =
    val any = handle(PollEvent).invokeExact(eventBuffer): Boolean
    Right(Option.when(any)(SdlEvent.decodeStamped(eventBuffer)))

  /** Waits up to `timeoutMillis` for an event. */
  def waitEvent(timeoutMillis: Int): Either[SdlError, Option[SdlEvent]] =
    val any = handle(WaitEventTimeout).invokeExact(eventBuffer, timeoutMillis): Boolean
    Right(Option.when(any)(SdlEvent.decode(eventBuffer)))

  /** As [[waitEvent]], with the time SDL gave the event. */
  def waitStamped(timeoutMillis: Int): Either[SdlError, Option[SdlEvent.Stamped]] =
    val any = handle(WaitEventTimeout).invokeExact(eventBuffer, timeoutMillis): Boolean
    Right(Option.when(any)(SdlEvent.decodeStamped(eventBuffer)))

  /** Queues an event that means nothing, which ends a wait for events. Any thread may do so. */
  def pushWake(): Either[SdlError, Unit] =
    scratch { area =>
      val event = area.allocate(SdlLayouts.EventSize, 8)
      event.set(ValueLayout.JAVA_INT, SdlLayouts.offset("SDL_CommonEvent.type"), SdlLayouts.eventType("SDL_EVENT_USER"))
      checked(PushEvent)(handle(PushEvent).invokeExact(event): Boolean)
    }

  /** Queues a quit event, as a window manager's close request would. */
  def pushQuit(): Either[SdlError, Unit] =
    scratch { area =>
      val event = area.allocate(SdlLayouts.EventSize, 8)
      event.set(ValueLayout.JAVA_INT, SdlLayouts.offset("SDL_CommonEvent.type"), SdlLayouts.eventType("SDL_EVENT_QUIT"))
      checked(PushEvent)(handle(PushEvent).invokeExact(event): Boolean)
    }

  /** SDL's clock, the one every event's timestamp is on. */
  def ticksNanos: Long = handle(GetTicksNS).invokeExact(): Long

  /** Queues a key press or release as the keyboard would; SDL stamps it when it is queued. */
  def pushKey(down: Boolean, key: Int, modifiers: Int): Either[SdlError, Unit] =
    scratch { area =>
      val event = area.allocate(SdlLayouts.EventSize, 8)
      val kind  = if down then "SDL_EVENT_KEY_DOWN" else "SDL_EVENT_KEY_UP"
      event.set(ValueLayout.JAVA_INT, SdlLayouts.offset("SDL_CommonEvent.type"), SdlLayouts.eventType(kind))
      event.set(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset("SDL_KeyboardEvent.key"), key)
      event.set(ValueLayout.JAVA_SHORT_UNALIGNED, SdlLayouts.offset("SDL_KeyboardEvent.mod"), modifiers.toShort)
      event.set(ValueLayout.JAVA_BYTE, SdlLayouts.offset("SDL_KeyboardEvent.down"), if down then 1.toByte else 0.toByte)
      checked(PushEvent)(handle(PushEvent).invokeExact(event): Boolean)
    }

  /** Queues committed text as an input method would. SDL keeps the address of a string it did not allocate itself
    * instead of copying it, so the text is placed in the binding's arena and stays there until [[close]]; a scratch
    * area would be freed before the event is polled.
    */
  def pushText(text: String): Either[SdlError, Unit] =
    scratch { area =>
      val event = area.allocate(SdlLayouts.EventSize, 8)
      event.set(
        ValueLayout.JAVA_INT,
        SdlLayouts.offset("SDL_CommonEvent.type"),
        SdlLayouts.eventType("SDL_EVENT_TEXT_INPUT")
      )
      event.set(ValueLayout.ADDRESS_UNALIGNED, SdlLayouts.offset("SDL_TextInputEvent.text"), arena.allocateFrom(text))
      checked(PushEvent)(handle(PushEvent).invokeExact(event): Boolean)
    }

  // ---- text input and cursors ----

  def startTextInput(window: SdlWindow): Either[SdlError, Unit] =
    checked(StartTextInput)(handle(StartTextInput).invokeExact(window.handle): Boolean)

  def textInputActive(window: SdlWindow): Boolean = handle(TextInputActive).invokeExact(window.handle): Boolean

  def stopTextInput(window: SdlWindow): Either[SdlError, Unit] =
    checked(StopTextInput)(handle(StopTextInput).invokeExact(window.handle): Boolean)

  /** Drops what the input method is composing and leaves text input on. */
  def clearComposition(window: SdlWindow): Either[SdlError, Unit] =
    checked(ClearComposition)(handle(ClearComposition).invokeExact(window.handle): Boolean)

  /** Tells the input method where the text being edited is, so it can put its candidate window beside it. */
  def setTextInputArea(window: SdlWindow, area: SdlRect, cursorOffset: Int): Either[SdlError, Unit] =
    scratch { scope =>
      val rect = scope.allocate(SdlLayouts.RectSize, 4)
      rect.set(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset("SDL_Rect.x"), area.x)
      rect.set(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset("SDL_Rect.y"), area.y)
      rect.set(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset("SDL_Rect.w"), area.width)
      rect.set(ValueLayout.JAVA_INT_UNALIGNED, SdlLayouts.offset("SDL_Rect.h"), area.height)
      checked(SetTextInputArea)(handle(SetTextInputArea).invokeExact(window.handle, rect, cursorOffset): Boolean)
    }

  def keyName(key: Int): String = SdlEvent.cString(handle(GetKeyName).invokeExact(key): MemorySegment)

  /** SDL keeps a copy of the icon, so the pixels are only lent for the call. */
  def setWindowIcon(window: SdlWindow, icon: SdlIcon): Either[SdlError, Unit] =
    scratch { area =>
      val pixels = area.allocateFrom(ValueLayout.JAVA_BYTE, IArray.genericWrapArray(icon.rgba).toArray*)
      val surface = handle(CreateSurfaceFrom).invokeExact(
        icon.width,
        icon.height,
        SdlLayouts.PixelFormatRgba32,
        pixels,
        icon.width * 4
      ): MemorySegment
      if surface.address() == 0L then Left(failed(CreateSurfaceFrom))
      else
        try checked(SetWindowIcon)(handle(SetWindowIcon).invokeExact(window.handle, surface): Boolean)
        finally handle(DestroySurface).invokeExact(surface): Unit
    }

  def createSystemCursor(cursor: SdlLayouts.SystemCursor): Either[SdlError, SdlCursor] =
    val created = handle(CreateSystemCursor).invokeExact(cursor.id): MemorySegment
    Either.cond(created.address() != 0L, SdlCursor(created), failed(CreateSystemCursor))

  def setCursor(cursor: SdlCursor): Either[SdlError, Unit] =
    checked(SetCursor)(handle(SetCursor).invokeExact(cursor.handle): Boolean)

  def destroyCursor(cursor: SdlCursor): Unit = handle(DestroyCursor).invokeExact(cursor.handle): Unit

  // ---- clipboard and primary selection ----

  def setClipboardText(text: String): Either[SdlError, Unit] =
    scratch(area => checked(SetClipboardText)(handle(SetClipboardText).invokeExact(area.allocateFrom(text)): Boolean))

  def clipboardText: Either[SdlError, Option[String]] =
    textOf(HasClipboardText, GetClipboardText)

  def setPrimarySelectionText(text: String): Either[SdlError, Unit] =
    scratch(area =>
      checked(SetPrimarySelectionText)(handle(SetPrimarySelectionText).invokeExact(area.allocateFrom(text)): Boolean)
    )

  def primarySelectionText: Either[SdlError, Option[String]] =
    textOf(HasPrimarySelectionText, GetPrimarySelectionText)

  /** The text SDL holds for `get` when `has` says there is one; the C string SDL allocates is freed here. */
  private def textOf(has: SdlFunction, get: SdlFunction): Either[SdlError, Option[String]] =
    if !(handle(has).invokeExact(): Boolean) then Right(None)
    else
      val text = handle(get).invokeExact(): MemorySegment
      if text.address() == 0L then Left(failed(get))
      else
        try Right(Some(SdlEvent.cString(text)))
        finally handle(Free).invokeExact(text): Unit

  // ---- file dialogs ----
  // Each returns at once and reports through `callback`, perhaps from another thread, perhaps before it returns. SDL
  // copies `location` before returning, so it lives only for the call.

  def showOpenFileDialog(
    callback: MemorySegment,
    userdata: MemorySegment,
    window: SdlWindow,
    location: Option[String]
  ): Unit =
    scratch(area =>
      handle(ShowOpenFileDialog).invokeExact(
        callback,
        userdata,
        window.handle,
        MemorySegment.NULL,
        0,
        cStringOrNull(area, location),
        false
      ): Unit
    )

  def showSaveFileDialog(
    callback: MemorySegment,
    userdata: MemorySegment,
    window: SdlWindow,
    location: Option[String]
  ): Unit =
    scratch(area =>
      handle(ShowSaveFileDialog).invokeExact(
        callback,
        userdata,
        window.handle,
        MemorySegment.NULL,
        0,
        cStringOrNull(area, location)
      ): Unit
    )

  def showOpenFolderDialog(
    callback: MemorySegment,
    userdata: MemorySegment,
    window: SdlWindow,
    location: Option[String]
  ): Unit =
    scratch(area =>
      handle(ShowOpenFolderDialog).invokeExact(
        callback,
        userdata,
        window.handle,
        cStringOrNull(area, location),
        false
      ): Unit
    )

  private def cStringOrNull(area: Arena, text: Option[String]): MemorySegment =
    text.fold(MemorySegment.NULL)(area.allocateFrom)

  /** Unloads the library; no call on this instance or its windows may follow. */
  def close(): Unit = arena.close()

object Sdl:

  /** What the desktop calls the application, for its icon and window rules; SDL would give the process's name, `java`.
    */
  private val KnownAs = "SDL_APP_ID" -> "serenity"

  /** The application shows the text being composed; the candidates stay the input method's own window. */
  private val DrawsComposition = "SDL_IME_IMPLEMENTED_UI" -> "composition"

  /** SDL would follow the last window's close request with a quit, and the window takes both as a request to close. A
    * quit from the system (macOS's Quit, the session ending) still arrives.
    */
  private val OneCloseRequest = "SDL_QUIT_ON_LAST_WINDOW_CLOSE" -> "0"

  /** EGL on every driver: on X11 SDL would otherwise make a GLX context, whose lookup answers any name, EGL ones
    * included, and Skia's look for EGL's extensions then reads from a function that is not there (#3035).
    */
  private val EglEverywhere = "SDL_VIDEO_FORCE_EGL" -> "1"

  /** The hints SDL is started with, the video driver first when one is chosen. */
  def initHints(videoDriver: Option[String]): List[(String, String)] =
    videoDriver.map("SDL_VIDEO_DRIVER" -> _).toList ++ List(KnownAs, DrawsComposition, OneCloseRequest, EglEverywhere)

  /** Loads libSDL3 (see [[SdlLibrary]]) and binds every function the binding calls. */
  def load(properties: Map[String, String], fileExists: Path => Boolean): Either[SdlError, Sdl] =
    val arena = Arena.ofShared()
    val loaded = SdlLibrary
      .load(SdlLibrary.candidates(properties, fileExists), SdlLibrary.open(_, arena))
      .flatMap((source, lookup) => SdlFunction.bindAll(lookup).map(handles => new Sdl(source, handles, arena)))
    loaded.left.foreach(_ => arena.close())
    loaded
