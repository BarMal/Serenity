package com.serenity.io

import java.lang.foreign.ValueLayout.{ADDRESS, JAVA_BYTE, JAVA_INT}
import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, SymbolLookup}
import java.nio.charset.StandardCharsets

import cats.effect.IO

/** `ShellExecuteW`, through the JDK's foreign function API: what Explorer does when a URL or file is opened. */
object WindowsShell:

  private val SwShowNormal = 1

  /** Win32 documents any result above 32 as success, and anything else as an error code. */
  def outcome(result: Long): Either[String, Unit] =
    if result > 32 then Right(()) else Left(s"ShellExecuteW returned $result")

  def open(target: String): IO[Unit] =
    IO.blocking(Shell32.execute(target))
      .flatMap(result => IO.fromEither(outcome(result).left.map(new IllegalStateException(_))))

  private object Shell32:

    private lazy val shellExecute =
      val linker = Linker.nativeLinker()
      linker.downcallHandle(
        SymbolLookup.libraryLookup("shell32.dll", Arena.global()).findOrThrow("ShellExecuteW"),
        FunctionDescriptor.of(ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT)
      )

    def execute(target: String): Long =
      val arena = Arena.ofConfined()
      try
        val result = shellExecute.invokeExact(
          MemorySegment.NULL,
          wide(arena, "open"),
          wide(arena, target),
          MemorySegment.NULL,
          MemorySegment.NULL,
          SwShowNormal
        ): MemorySegment
        result.address()
      finally arena.close()

    private def wide(arena: Arena, text: String): MemorySegment =
      arena.allocateFrom(JAVA_BYTE, (text + "\u0000").getBytes(StandardCharsets.UTF_16LE)*)
