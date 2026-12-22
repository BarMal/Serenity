package com.serenity.diagnostics

import scala.jdk.CollectionConverters.*

import cats.effect.{ExitCode, IO}
import ch.qos.logback.classic.LoggerContext
import jdk.jfr.{FlightRecorder, RecordingState}
import org.slf4j.LoggerFactory

/** How the editor's launch leaves the process: through [[NativeExit]], never through libc's `exit()`, whose exit
  * handlers can wait for good after the editor has released everything (#2507). `_exit` keeps nothing the JVM still
  * buffers, so what it would have written on the way out is written first; what the editor already wrote is in the
  * kernel's hands, and its session and documents were synced to disk as they were saved.
  */
object ProcessEnding:

  /** What the JVM itself exits with on SIGTERM: 128 plus the signal's number. */
  val SignalledExitCode: Int = 128 + 15

  /** Runs `program`, then ends the process with its exit code; cancelled, as a signal cancels it, ends it with
    * [[SignalledExitCode]] once every release inside it has run.
    */
  def natively(
    program: IO[ExitCode],
    release: IO[Unit] = releaseOutputs,
    end: Int => Unit = NativeExit.now
  ): IO[ExitCode] =
    def ending(code: Int): IO[Unit] = release.handleError(_.printStackTrace()) >> IO(end(code))
    program.flatTap(code => ending(code.code)).onCancel(ending(SignalledExitCode))

  /** Writes what the JVM would have written on its way out: running flight recordings that have a file, and the logs.
    */
  val releaseOutputs: IO[Unit] = IO.blocking {
    if ModuleLayer.boot().findModule("jdk.jfr").isPresent && FlightRecorder.isInitialized then
      FlightRecorder.getFlightRecorder.getRecordings.asScala
        .filter(recording => recording.getState == RecordingState.RUNNING && Option(recording.getDestination).isDefined)
        .foreach(_.stop())
    LoggerFactory.getILoggerFactory match
      case logging: LoggerContext => logging.stop()
      case _                      => ()
    System.out.flush()
    System.err.flush()
  }
