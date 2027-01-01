package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, ValueLayout}
import java.lang.invoke.MethodHandle
import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.renderer.DeviceArea

/** The buffers a window's frames are drawn into and shown from, one after another (#2489). Use it on the thread the
  * window's GL context is current on.
  */
trait WindowBuffers:

  /** How many swaps ago the buffer now drawn into was shown, while it still holds what it showed; none when nothing can
    * be said of what it holds. To be asked once for each swap, before anything is drawn for it.
    */
  def age: Option[Int]

  /** Shows the buffer. `changed` is what differs from the one shown before it, in device pixels from the top left of a
    * window `heightPx` tall, or none for all of it; it is a hint, and may be ignored.
    */
  def swap(changed: Option[List[DeviceArea]], heightPx: Int): Either[SdlError, Unit]

object WindowBuffers:

  /** The buffers of `window` through EGL where it answers for them, else ones nothing is known of. */
  def of(sdl: Sdl, window: SdlWindow): WindowBuffers =
    EglWindowBuffers.open(sdl, window).getOrElse(unknown(sdl, window))

  /** Buffers whose age is never told, so that every frame is copied whole. */
  def unknown(sdl: Sdl, window: SdlWindow): WindowBuffers = new WindowBuffers:
    val age: Option[Int]                                                               = None
    def swap(changed: Option[List[DeviceArea]], heightPx: Int): Either[SdlError, Unit] = sdl.glSwapWindow(window)

/** `EGL_EXT_buffer_age` and `EGL_KHR_swap_buffers_with_damage` on the EGL surface current on the calling thread.
  *
  * The changed areas go to the swap only on Wayland and with no swap interval. There SDL's own swap is this one EGL
  * call for a window that is shown; with an interval it also paces frames by the compositor's callbacks, which is not
  * ours to repeat, and on X11 it does work of its own after the swap.
  */
final private[sdl] class EglWindowBuffers(
    sdl: Sdl,
    window: SdlWindow,
    display: MemorySegment,
    calls: EglWindowBuffers.Calls,
    onWayland: Boolean
) extends WindowBuffers:

  private val steady = new AtomicReference(SteadySwaps.none)

  def age: Option[Int] =
    val told = surface.flatMap(calls.bufferAge(display, _))
    val now  = steady.updateAndGet(_.asked(surfaceSize, sdl.windowSizeInPixels(window).toOption))
    told.filter(now.trusts)

  def swap(changed: Option[List[DeviceArea]], heightPx: Int): Either[SdlError, Unit] =
    val _ = steady.updateAndGet(_.swapped(surfaceSize))
    val shown =
      for
        areas <- changed
        swap  <- calls.swapWithDamage
        if onWayland && sdl.glSwapInterval.contains(0) && !sdl.isHidden(window)
        current <- surface
      yield swap(display, current, areas, heightPx)
    shown.filter(identity).fold(sdl.glSwapWindow(window))(_ => Right(()))

  private def surface: Option[MemorySegment] = calls.currentSurface

  private def surfaceSize: Option[(Int, Int)] = surface.flatMap(calls.size(display, _))

/** The swaps made one after another while the window kept one size. Mesa finds out that a window was resized only when
  * the next frame is first drawn into, and then hands out new, empty buffers: until then it tells the old one's age, so
  * an age is to be believed only within these swaps.
  */
final private[sdl] case class SteadySwaps(size: Option[(Int, Int)], count: Int):

  /** A frame is about to be drawn, into buffers of size `surface` on a window that is now of size `window`. */
  def asked(surface: Option[(Int, Int)], window: Option[(Int, Int)]): SteadySwaps =
    val same = surface.filter(window.contains)
    SteadySwaps(same, if same.isDefined && (count == 0 || size == same) then count else 0)

  /** The frame was drawn, and its buffer turned out to be of size `surface`. */
  def swapped(surface: Option[(Int, Int)]): SteadySwaps =
    if size.isDefined && size == surface then copy(count = count + 1) else SteadySwaps.none

  def trusts(age: Int): Boolean = age >= 1 && age <= count

private[sdl] object SteadySwaps:
  val none: SteadySwaps = SteadySwaps(None, 0)

private[sdl] object EglWindowBuffers:

  private val EglExtensions = 0x3055
  private val EglDraw       = 0x3059
  private val EglBufferAge  = 0x313d
  private val EglHeight     = 0x3056
  private val EglWidth      = 0x3057
  private val EglTrue       = 1

  private val Pointer = ValueLayout.ADDRESS
  private val Int32   = ValueLayout.JAVA_INT

  /** The EGL functions used, bound once. `swapWithDamage` answers whether the swap was made. */
  final class Calls(
      current: MethodHandle,
      query: MethodHandle,
      val swapWithDamage: Option[(MemorySegment, MemorySegment, List[DeviceArea], Int) => Boolean]
  ):

    def currentSurface: Option[MemorySegment] =
      val surface = current.invokeExact(EglDraw): MemorySegment
      Option.when(surface.address() != 0L)(surface)

    def bufferAge(display: MemorySegment, surface: MemorySegment): Option[Int] = ask(display, surface, EglBufferAge)

    /** The size of the buffers the surface has now, which follows the window's at the next draw. */
    def size(display: MemorySegment, surface: MemorySegment): Option[(Int, Int)] =
      ask(display, surface, EglWidth).zip(ask(display, surface, EglHeight))

    private def ask(display: MemorySegment, surface: MemorySegment, attribute: Int): Option[Int] =
      scoped { arena =>
        val out = arena.allocate(Int32)
        val ok  = query.invokeExact(display, surface, attribute, out): Int
        Option.when(ok == EglTrue)(out.get(Int32, 0L))
      }

  def open(sdl: Sdl, window: SdlWindow): Option[WindowBuffers] =
    val linker = Linker.nativeLinker()
    def bind(name: String, descriptor: FunctionDescriptor): Option[MethodHandle] =
      sdl.glProcAddress(name).map(linker.downcallHandle(_, descriptor))
    for
      display    <- sdl.eglDisplay
      extensions <- bind("eglQueryString", FunctionDescriptor.of(Pointer, Pointer, Int32)).map(extensionsOf(_, display))
      if extensions("EGL_EXT_buffer_age")
      current <- bind("eglGetCurrentSurface", FunctionDescriptor.of(Pointer, Int32))
      query   <- bind("eglQuerySurface", FunctionDescriptor.of(Int32, Pointer, Pointer, Int32, Pointer))
    yield
      val swap = List("KHR", "EXT")
        .find(vendor => extensions(s"EGL_${vendor}_swap_buffers_with_damage"))
        .flatMap(vendor =>
          bind(
            s"eglSwapBuffersWithDamage$vendor",
            FunctionDescriptor.of(Int32, Pointer, Pointer, Pointer, Int32)
          )
        )
      new EglWindowBuffers(
        sdl,
        window,
        display,
        Calls(current, query, swap.map(handle => swapWith(handle))),
        onWayland = sdl.currentVideoDriver.contains("wayland")
      )

  private def extensionsOf(queryString: MethodHandle, display: MemorySegment): Set[String] =
    val text = queryString.invokeExact(display, EglExtensions): MemorySegment
    if text.address() == 0L then Set.empty else SdlEvent.cString(text).split(' ').toSet

  /** EGL counts rows from the bottom of the window. No areas at all would tell it that everything changed, so a swap
    * that changes nothing names one pixel.
    */
  private def swapWith(
    handle: MethodHandle
  )(display: MemorySegment, surface: MemorySegment, areas: List[DeviceArea], heightPx: Int): Boolean =
    scoped { arena =>
      val named = if areas.isEmpty then List(DeviceArea(0, 0, 1, 1)) else areas
      val rects = named.flatMap(area => List(area.left, heightPx - area.top - area.height, area.width, area.height))
      val sent  = arena.allocateFrom(Int32, rects*)
      val ok    = handle.invokeExact(display, surface, sent, named.length): Int
      ok == EglTrue
    }

  private def scoped[A](use: Arena => A): A =
    val arena = Arena.ofConfined()
    try use(arena)
    finally arena.close()
