package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, ValueLayout}
import java.lang.invoke.MethodHandle
import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.renderer.DeviceArea

/** A window's buffers as a compositor hands them out: `count` of them in turn, each holding what it last showed. The
  * `offscreen` driver has only one, so the others are kept here and put into the window's framebuffer when it is asked
  * for its age. One never shown, or taken away by [[recycle]], is magenta all over and has no age. With `tellsAge`
  * unset, no buffer's age is told, which has every frame copied whole.
  */
final class RotatedBuffers(sdl: Sdl, window: SdlWindow, count: Int, width: Int, height: Int, tellsAge: Boolean)
    extends WindowBuffers:
  import RotatedBuffers.*

  final private case class Turn(swaps: Int, shownAt: Map[Int, Int], changes: Vector[Option[List[DeviceArea]]]):
    def slot: Int = swaps % count

  private val turn = new AtomicReference(Turn(0, Map.empty, Vector.empty))
  private val gl   = new Calls(sdl)

  private val slots = Vector.fill(count) {
    val buffer = gl.generated("glGenRenderbuffers")
    val frame  = gl.generated("glGenFramebuffers")
    gl.keeping {
      gl.bindRenderbuffer.invokeExact(Renderbuffer, buffer): Unit
      gl.storage.invokeExact(Renderbuffer, Rgba8, width, height): Unit
      gl.bindFramebuffer.invokeExact(Framebuffer, frame): Unit
      gl.attach.invokeExact(Framebuffer, ColorAttachment, Renderbuffer, buffer): Unit
    }
    frame
  }

  /** What each swap so far said had changed. */
  def changes: Vector[Option[List[DeviceArea]]] = turn.get.changes

  /** Takes every buffer away, as a compositor may: the ones handed out next hold nothing of what was shown. */
  def recycle(): Unit =
    val _ = turn.updateAndGet(_.copy(shownAt = Map.empty))

  def age: Option[Int] =
    val now   = turn.get
    val shown = now.shownAt.get(now.slot)
    gl.keeping {
      gl.disable.invokeExact(ScissorTest): Unit
      shown match
        case Some(_) => gl.copy(from = slots(now.slot), to = 0, width, height)
        case None    => gl.fill(0, Magenta)
    }
    shown.map(now.swaps - _).filter(_ => tellsAge)

  def swap(changed: Option[List[DeviceArea]], heightPx: Int): Either[SdlError, Unit] =
    val now = turn.get
    gl.keeping {
      gl.disable.invokeExact(ScissorTest): Unit
      gl.copy(from = 0, to = slots(now.slot), width, height)
    }
    turn.set(Turn(now.swaps + 1, now.shownAt + (now.slot -> now.swaps), now.changes :+ changed))
    sdl.glSwapWindow(window)

object RotatedBuffers:

  private val Framebuffer         = 0x8d40
  private val ReadFramebuffer     = 0x8ca8
  private val DrawFramebuffer     = 0x8ca9
  private val Renderbuffer        = 0x8d41
  private val ColorAttachment     = 0x8ce0
  private val Rgba8               = 0x8058
  private val ScissorTest         = 0x0c11
  private val Color               = 0x1800
  private val ColorBit            = 0x4000
  private val Nearest             = 0x2600
  private val DrawBinding         = 0x8ca6
  private val ReadBinding         = 0x8caa
  private val RenderbufferBinding = 0x8ca7

  private val Magenta = List(1.0f, 0.0f, 1.0f, 1.0f)

  final private class Calls(sdl: Sdl):
    private val Int32   = ValueLayout.JAVA_INT
    private val Pointer = ValueLayout.ADDRESS

    private def call(name: String, descriptor: FunctionDescriptor): MethodHandle =
      val address = sdl.glProcAddress(name).getOrElse(throw new IllegalStateException(s"no $name"))
      Linker.nativeLinker().downcallHandle(address, descriptor)

    val bindFramebuffer  = call("glBindFramebuffer", FunctionDescriptor.ofVoid(Int32, Int32))
    val bindRenderbuffer = call("glBindRenderbuffer", FunctionDescriptor.ofVoid(Int32, Int32))
    val storage          = call("glRenderbufferStorage", FunctionDescriptor.ofVoid(Int32, Int32, Int32, Int32))
    val attach           = call("glFramebufferRenderbuffer", FunctionDescriptor.ofVoid(Int32, Int32, Int32, Int32))
    val disable          = call("glDisable", FunctionDescriptor.ofVoid(Int32))

    private val enable    = call("glEnable", FunctionDescriptor.ofVoid(Int32))
    private val isEnabled = call("glIsEnabled", FunctionDescriptor.of(ValueLayout.JAVA_BYTE, Int32))
    private val getInt    = call("glGetIntegerv", FunctionDescriptor.ofVoid(Int32, Pointer))
    private val clear     = call("glClearBufferfv", FunctionDescriptor.ofVoid(Int32, Int32, Pointer))

    private val blit = call(
      "glBlitFramebuffer",
      FunctionDescriptor.ofVoid(Int32, Int32, Int32, Int32, Int32, Int32, Int32, Int32, Int32, Int32)
    )

    def generated(name: String): Int =
      scoped { arena =>
        val out = arena.allocate(Int32)
        call(name, FunctionDescriptor.ofVoid(Int32, Pointer)).invokeExact(1, out): Unit
        out.get(Int32, 0L)
      }

    def copy(from: Int, to: Int, width: Int, height: Int): Unit =
      bindFramebuffer.invokeExact(ReadFramebuffer, from): Unit
      bindFramebuffer.invokeExact(DrawFramebuffer, to): Unit
      blit.invokeExact(0, 0, width, height, 0, 0, width, height, ColorBit, Nearest): Unit

    def fill(target: Int, color: List[Float]): Unit =
      scoped { arena =>
        bindFramebuffer.invokeExact(DrawFramebuffer, target): Unit
        clear.invokeExact(Color, 0, arena.allocateFrom(ValueLayout.JAVA_FLOAT, color*)): Unit
      }

    /** Skia keeps its own account of the state `work` changes, so it is put back as it was. */
    def keeping[A](work: => A): A =
      val (draw, read, buffer) = (bound(DrawBinding), bound(ReadBinding), bound(RenderbufferBinding))
      val scissored            = (isEnabled.invokeExact(ScissorTest): Byte) != 0
      try work
      finally
        bindFramebuffer.invokeExact(DrawFramebuffer, draw): Unit
        bindFramebuffer.invokeExact(ReadFramebuffer, read): Unit
        bindRenderbuffer.invokeExact(Renderbuffer, buffer): Unit
        if scissored then enable.invokeExact(ScissorTest): Unit

    private def bound(binding: Int): Int =
      scoped { arena =>
        val out = arena.allocate(Int32)
        getInt.invokeExact(binding, out): Unit
        out.get(Int32, 0L)
      }

    private def scoped[A](use: Arena => A): A =
      val arena = Arena.ofConfined()
      try use(arena)
      finally arena.close()
