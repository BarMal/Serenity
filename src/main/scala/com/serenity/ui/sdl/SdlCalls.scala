package com.serenity.ui.sdl

import java.lang.foreign.{Arena, MemorySegment}
import java.lang.invoke.MethodHandle

/** The bound functions of one loaded library and the ways [[Sdl]] and its parts call them. */
final private[sdl] class SdlCalls(handles: Map[SdlFunction, MethodHandle]):

  def handle(function: SdlFunction): MethodHandle = handles(function)

  def errorText: String =
    SdlEvent.cString(handle(SdlFunction.GetError).invokeExact(): MemorySegment)

  def failed(function: SdlFunction): SdlError = SdlError.Call(function.symbol, errorText)

  /** Runs `call` and turns `false` into SDL's error. */
  def checked(function: SdlFunction)(call: => Boolean): Either[SdlError, Unit] =
    if call then Right(()) else Left(failed(function))

  /** Runs `use` on a scratch area that is freed when it returns. */
  def scratch[A](use: Arena => A): A =
    val area = Arena.ofConfined()
    try use(area)
    finally area.close()
