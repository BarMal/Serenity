package com.serenity.input

import java.lang.foreign.ValueLayout.{ADDRESS, JAVA_BYTE, JAVA_INT, JAVA_LONG}
import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, SymbolLookup}
import java.lang.invoke.MethodHandle
import java.nio.charset.StandardCharsets

import scala.concurrent.duration.*

import cats.effect.IO

/** The Win32 clipboard, through the JDK's foreign function API: `CF_UNICODETEXT` in and out of `user32`. Each call
  * opens, uses and closes the clipboard inside one blocking step, since Win32 ties an open clipboard to the thread that
  * opened it.
  */
object WindowsClipboard:

  private val CfUnicodeText = 13
  private val GmemMoveable  = 0x0002

  val OpenAttempts: Int                      = 10
  private val OpenRetryDelay: FiniteDuration = 40.millis

  def apply(): SystemClipboard[IO] =
    SystemClipboard(
      readText = whenOpen(IO.blocking(Win32.read())).map(_.flatten),
      writeText = text => whenOpen(IO.blocking(Win32.write(encode(text)))).map(_.flatten)
    )

  /** Runs `attempt` until it finds the clipboard free (`Some`), waiting between tries; another app may hold it. */
  private[input] def whenOpen[A](attempt: IO[Option[A]]): IO[Either[ClipboardFailure, A]] =
    def go(remaining: Int): IO[Either[ClipboardFailure, A]] =
      attempt.flatMap {
        case Some(result)          => IO.pure(Right(result))
        case None if remaining > 1 => IO.sleep(OpenRetryDelay) >> go(remaining - 1)
        case None                  => IO.pure(Left(ClipboardFailure.SystemUnavailable("another app is using it")))
      }
    go(OpenAttempts)

  private[input] def encode(text: String): Array[Byte] =
    (text + "\u0000").getBytes(StandardCharsets.UTF_16LE)

  /** Up to the first zero character, or the whole buffer when another app left it out. */
  private[input] def decode(bytes: Array[Byte]): String =
    val units = bytes.grouped(2).filter(_.length == 2).takeWhile(unit => unit(0) != 0 || unit(1) != 0).flatten.toArray
    new String(units, StandardCharsets.UTF_16LE)

  /** The `user32` and `kernel32` calls. `None` when the clipboard could not be opened, so the caller can retry. */
  private object Win32:
    private lazy val linker   = Linker.nativeLinker()
    private lazy val user32   = SymbolLookup.libraryLookup("user32.dll", Arena.global())
    private lazy val kernel32 = SymbolLookup.libraryLookup("kernel32.dll", Arena.global())

    private def function(library: SymbolLookup, name: String, descriptor: FunctionDescriptor): MethodHandle =
      linker.downcallHandle(library.findOrThrow(name), descriptor)

    private lazy val openClipboard  = function(user32, "OpenClipboard", FunctionDescriptor.of(JAVA_INT, ADDRESS))
    private lazy val closeClipboard = function(user32, "CloseClipboard", FunctionDescriptor.of(JAVA_INT))
    private lazy val emptyClipboard = function(user32, "EmptyClipboard", FunctionDescriptor.of(JAVA_INT))
    private lazy val formatAvailable =
      function(user32, "IsClipboardFormatAvailable", FunctionDescriptor.of(JAVA_INT, JAVA_INT))
    private lazy val getData = function(user32, "GetClipboardData", FunctionDescriptor.of(ADDRESS, JAVA_INT))
    private lazy val setData = function(user32, "SetClipboardData", FunctionDescriptor.of(ADDRESS, JAVA_INT, ADDRESS))
    private lazy val globalAlloc =
      function(kernel32, "GlobalAlloc", FunctionDescriptor.of(ADDRESS, JAVA_INT, JAVA_LONG))
    private lazy val globalLock   = function(kernel32, "GlobalLock", FunctionDescriptor.of(ADDRESS, ADDRESS))
    private lazy val globalUnlock = function(kernel32, "GlobalUnlock", FunctionDescriptor.of(JAVA_INT, ADDRESS))
    private lazy val globalSize   = function(kernel32, "GlobalSize", FunctionDescriptor.of(JAVA_LONG, ADDRESS))
    private lazy val globalFree   = function(kernel32, "GlobalFree", FunctionDescriptor.of(ADDRESS, ADDRESS))

    private def isNull(segment: MemorySegment): Boolean = segment.address() == 0L

    /** A cleanup call's result is not needed: by then the outcome is already decided. */
    private def ignore[A](result: A): Unit = ()

    private def opened[A](body: => Either[ClipboardFailure, A]): Option[Either[ClipboardFailure, A]] =
      if (openClipboard.invokeExact(MemorySegment.NULL): Int) == 0 then None
      else
        try Some(body)
        finally ignore(closeClipboard.invokeExact(): Int)

    private def failed(step: String): ClipboardFailure =
      ClipboardFailure.SystemUnavailable(s"$step failed")

    def read(): Option[Either[ClipboardFailure, Option[String]]] =
      opened {
        if (formatAvailable.invokeExact(CfUnicodeText): Int) == 0 then Right(None)
        else
          val handle = getData.invokeExact(CfUnicodeText): MemorySegment
          if isNull(handle) then Left(failed("GetClipboardData"))
          else
            val pointer = globalLock.invokeExact(handle): MemorySegment
            if isNull(pointer) then Left(failed("GlobalLock"))
            else
              try
                val size = globalSize.invokeExact(handle): Long
                Right(Some(decode(pointer.reinterpret(size).toArray(JAVA_BYTE))))
              finally ignore(globalUnlock.invokeExact(handle): Int)
      }

    def write(bytes: Array[Byte]): Option[Either[ClipboardFailure, Unit]] =
      opened {
        if (emptyClipboard.invokeExact(): Int) == 0 then Left(failed("EmptyClipboard"))
        else
          val handle = globalAlloc.invokeExact(GmemMoveable, bytes.length.toLong): MemorySegment
          if isNull(handle) then Left(failed("GlobalAlloc"))
          else
            val pointer = globalLock.invokeExact(handle): MemorySegment
            if isNull(pointer) then
              ignore(globalFree.invokeExact(handle): MemorySegment)
              Left(failed("GlobalLock"))
            else
              MemorySegment.copy(
                MemorySegment.ofArray(bytes),
                0L,
                pointer.reinterpret(bytes.length.toLong),
                0L,
                bytes.length.toLong
              )
              ignore(globalUnlock.invokeExact(handle): Int)
              // Once set, the memory is the clipboard's; it is freed here only when setting failed.
              if isNull(setData.invokeExact(CfUnicodeText, handle): MemorySegment) then
                ignore(globalFree.invokeExact(handle): MemorySegment)
                Left(failed("SetClipboardData"))
              else Right(())
      }
