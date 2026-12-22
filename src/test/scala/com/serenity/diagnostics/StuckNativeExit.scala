package com.serenity.diagnostics

import java.lang.foreign.{FunctionDescriptor, Linker, MemorySegment, ValueLayout}

/** Makes libc's `exit()` hang the way a native library's exit handler can (#2507: libGLX's destructor waiting on an
  * Xlib lock that a thread parked by the JVM's exit still holds): it registers `pause()` as an exit handler, so a JVM
  * that ends through `exit()` (a normal return, `System.exit`, `Runtime.halt`) never finishes, while `_exit` skips it.
  */
object StuckNativeExit:

  def install(): Unit =
    val linker = Linker.nativeLinker()
    val lookup = linker.defaultLookup()
    val pause  = lookup.find("pause").orElseThrow()
    // glibc exports `atexit` only from its static libc_nonshared, so the dynamic symbol is `__cxa_atexit`; it calls
    // the handler with `arg`, which `pause` ignores.
    val register = linker.downcallHandle(
      lookup.find("__cxa_atexit").orElseThrow(),
      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.ADDRESS)
    )
    val result = register.invokeWithArguments(pause, MemorySegment.NULL, MemorySegment.NULL).asInstanceOf[Int]
    if result != 0 then throw new IllegalStateException(s"registering the exit handler failed with $result")
