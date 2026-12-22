package com.serenity.diagnostics

import java.lang.foreign.{FunctionDescriptor, Linker, ValueLayout}
import java.lang.invoke.MethodHandle
import java.lang.management.ManagementFactory

import com.sun.management.HotSpotDiagnosticMXBean

import scala.jdk.OptionConverters.*
import scala.util.Try

/** Ends the process through libc's `_exit`, which skips the exit handlers and library destructors that `exit()` runs.
  * Every other way out of the JVM, `Runtime.halt` included, ends in `exit()`, and one of those handlers can wait for
  * good: libGLX's destructor waits for an Xlib lock that AWT's X thread holds while the JVM's exit has parked it
  * (#2507). Where `_exit` cannot be found, or the JVM must write something on its way out (an AOT training run's
  * configuration), it ends through `Runtime.halt`, which writes it and runs no shutdown hooks.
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

  /** Whether the JVM was asked to write something as it exits: an AOT training run's configuration or cache, or a
    * dynamic CDS archive. `_exit` would end the process before the JVM writes it, leaving an empty file.
    */
  def writesAtExit(option: String => Option[String]): Boolean =
    option("AOTMode").contains("record") ||
      option("AOTCacheOutput").exists(_.nonEmpty) ||
      option("ArchiveClassesAtExit").exists(_.nonEmpty)

  private lazy val keepsExitWrites: Boolean =
    writesAtExit(name =>
      Try(ManagementFactory.getPlatformMXBean(classOf[HotSpotDiagnosticMXBean]).getVMOption(name).getValue).toOption
    )

  def now(code: Int): Unit =
    exit.filterNot(_ => keepsExitWrites).fold(Runtime.getRuntime.halt(code))(handle => handle.invokeExact(code): Unit)
