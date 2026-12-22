package com.serenity.diagnostics

import java.lang.foreign.{FunctionDescriptor, Linker, ValueLayout}
import java.lang.invoke.MethodHandle

import scala.jdk.OptionConverters.*
import scala.util.Try

/** Ends the process through libc's `_exit`, which skips the exit handlers and library destructors that `exit()` runs.
  * Every other way out of the JVM, `Runtime.halt` included, ends in `exit()`, and one of those handlers can wait for
  * good: libGLX's destructor waits for an Xlib lock that AWT's X thread holds while the JVM's exit has parked it
  * (#2507). Where `_exit` cannot be found, it falls back to `Runtime.halt`.
  */
object NativeExit:

  private val exit: Option[MethodHandle] = Try {
    val linker = Linker.nativeLinker()
    linker
      .defaultLookup()
      .find("_exit")
      .toScala
      .map(linker.downcallHandle(_, FunctionDescriptor.ofVoid(ValueLayout.JAVA_INT)))
  }.toOption.flatten

  def now(code: Int): Unit =
    exit.fold(Runtime.getRuntime.halt(code))(handle => handle.invokeExact(code): Unit)
