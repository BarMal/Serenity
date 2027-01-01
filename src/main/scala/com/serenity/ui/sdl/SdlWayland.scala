package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, SymbolLookup, ValueLayout}
import java.lang.invoke.MethodHandle

import scala.jdk.OptionConverters.*
import scala.util.Try

import cats.syntax.all.*

/** The few libwayland-client requests a borderless window needs to start a move after the press that began it (#2380):
  * SDL keeps its own seat and press serial private, so the window binds a seat of its own on SDL's display.
  *
  * The protocol's request helpers are inline functions in the headers over `wl_proxy_marshal_flags`, so they are made
  * here from it, with the opcodes the protocol gives. Proxies are passed as 64-bit integers, as SDL hands them over.
  */
final private[sdl] class SdlWayland private (
    marshalNew: MethodHandle,
    marshalBind: MethodHandle,
    marshalMove: MethodHandle,
    addListenerHandle: MethodHandle,
    destroyHandle: MethodHandle,
    versionHandle: MethodHandle,
    registryInterface: Long,
    seatInterface: Long,
    pointerInterface: Long
):
  import SdlWayland.*

  /** `wl_display_get_registry`. */
  def registry(display: Long): Long =
    marshalNew.invokeExact(display, DisplayGetRegistry, registryInterface, version(display), 0, 0L): Long

  /** `wl_registry_bind` of the `wl_seat` called `name`, at version 1, whose pointer then has only version 1's events.
    */
  def bindSeat(registry: Long, name: Int): Long =
    marshalBind.invokeExact(
      registry,
      RegistryBind,
      seatInterface,
      1,
      0,
      name,
      interfaceName(seatInterface),
      1,
      0L
    ): Long

  /** `wl_seat_get_pointer`. */
  def pointer(seat: Long): Long =
    marshalNew.invokeExact(seat, SeatGetPointer, pointerInterface, version(seat), 0, 0L): Long

  /** `listener` is an array of function pointers, one for each of the object's events, which must outlive it. */
  def addListener(proxy: Long, listener: MemorySegment): Boolean =
    (addListenerHandle.invokeExact(proxy, listener.address(), 0L): Int) == 0

  /** At version 1 a seat and a pointer have no destructor request, so a proxy is only forgotten. */
  def destroy(proxy: Long): Unit = destroyHandle.invokeExact(proxy): Unit

  /** `xdg_toplevel_move`: the compositor moves the window, following the pointer, until the button pressed with
    * `serial` is released.
    */
  def move(toplevel: Long, seat: Long, serial: Int): Unit =
    val _ = marshalMove.invokeExact(toplevel, ToplevelMove, 0L, version(toplevel), 0, seat, serial): Long

  /** The names the bound interfaces give themselves: `wl_registry`, `wl_seat` and `wl_pointer`. */
  def interfaceNames: List[String] = List(registryInterface, seatInterface, pointerInterface).map(nameOf)

  private def version(proxy: Long): Int = versionHandle.invokeExact(proxy): Int

private[sdl] object SdlWayland:

  val Library = "libwayland-client.so.0"

  // The protocol's opcodes: wayland.xml and xdg-shell.xml, in the order their requests are declared.
  private val DisplayGetRegistry = 1
  private val RegistryBind       = 0
  private val SeatGetPointer     = 0
  private val ToplevelMove       = 5

  /** A `wl_interface` begins with its name. */
  private val Memory: MemorySegment = MemorySegment.NULL.reinterpret(Long.MaxValue)

  private def interfaceName(interface: Long): Long = Memory.get(ValueLayout.JAVA_LONG, interface)

  private val Proxy   = ValueLayout.JAVA_LONG
  private val Uint32  = ValueLayout.JAVA_INT
  private val Marshal = Seq(Proxy, Uint32, Proxy, Uint32, Uint32)

  // Fixed arguments, then the request's own: `wl_proxy_marshal_flags` is variadic from its sixth.
  private val NewObject  = FunctionDescriptor.of(Proxy, Marshal :+ Proxy*)
  private val BindObject = FunctionDescriptor.of(Proxy, Marshal ++ Seq(Uint32, Proxy, Uint32, Proxy)*)
  private val MoveCall   = FunctionDescriptor.of(Proxy, Marshal ++ Seq(Proxy, Uint32)*)

  /** The library SDL loaded for its Wayland driver: the same soname finds the copy already in the process. */
  def open(arena: Arena): Either[SdlError, SdlWayland] =
    Try(SymbolLookup.libraryLookup(Library, arena)).toEither
      .leftMap(failure => SdlError.WaylandUnavailable(s"$Library: ${failure.getMessage}"))
      .flatMap(bind)

  private def bind(lookup: SymbolLookup): Either[SdlError, SdlWayland] =
    val linker   = Linker.nativeLinker()
    val variadic = Linker.Option.firstVariadicArg(Marshal.size)
    def address(symbol: String): Either[SdlError, MemorySegment] =
      lookup.find(symbol).toScala.toRight(SdlError.WaylandUnavailable(s"no $symbol"))
    def function(symbol: String, descriptor: FunctionDescriptor, options: Linker.Option*) =
      address(symbol).map(linker.downcallHandle(_, descriptor, options*))
    (
      function("wl_proxy_marshal_flags", NewObject, variadic),
      function("wl_proxy_marshal_flags", BindObject, variadic),
      function("wl_proxy_marshal_flags", MoveCall, variadic),
      function("wl_proxy_add_listener", FunctionDescriptor.of(Uint32, Proxy, Proxy, Proxy)),
      function("wl_proxy_destroy", FunctionDescriptor.ofVoid(Proxy)),
      function("wl_proxy_get_version", FunctionDescriptor.of(Uint32, Proxy)),
      address("wl_registry_interface"),
      address("wl_seat_interface"),
      address("wl_pointer_interface")
    ).mapN((newObject, bindObject, move, addListener, destroy, version, registry, seat, pointer) =>
      new SdlWayland(
        newObject,
        bindObject,
        move,
        addListener,
        destroy,
        version,
        registry.address(),
        seat.address(),
        pointer.address()
      )
    )

  private def nameOf(interface: Long): String = SdlEvent.cString(MemorySegment.ofAddress(interfaceName(interface)))
