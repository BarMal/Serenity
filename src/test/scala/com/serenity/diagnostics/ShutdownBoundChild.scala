package com.serenity.diagnostics

import scala.concurrent.duration.*

import cats.effect.unsafe.IORuntimeConfig
import cats.effect.{ExitCode, IO, IOApp, Resource}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

/** Run by [[ShutdownBoundSpec]] in a separate JVM: an `IOApp` shaped like `Main`, whose shutdown can be made to hang.
  * The first argument names what to do; `child.hookTimeoutSeconds` and `child.dumpAfterSeconds` shorten the bounds so
  * the spec does not wait the real 8 and 10 seconds.
  */
object ShutdownBoundChild extends IOApp:

  private def seconds(property: String): Option[FiniteDuration] =
    Option(System.getProperty(property)).map(_.toInt.seconds)

  override def runtimeConfig: IORuntimeConfig =
    seconds("child.hookTimeoutSeconds").fold(super.runtimeConfig)(
      ShutdownWatchdog.withHookTimeout(super.runtimeConfig, _)
    )

  private given Logger[IO]             = NoOpLogger[IO]
  private given ledger: ShutdownLedger = ShutdownLedger.recording()

  private val watchdog = new ShutdownWatchdog(ledger)

  private val report: String => Unit = text => System.out.println(text)

  private val stuckRelease: Resource[IO, Unit] =
    ShutdownTrace.traced("stuck window")(Resource.make(IO.unit)(_ => IO.never))

  private val ready: IO[Unit] = IO(System.out.println("READY"))

  /** A shutdown hook that never returns, as a native or toolkit hook can: the JVM waits for every hook, so this alone
    * keeps it alive after the program itself has finished cancelling.
    */
  private val stuckHook: Thread =
    new Thread(() => new java.util.concurrent.CountDownLatch(1).await(), "stuck shutdown hook")

  private val hookInstalled: IO[Unit] =
    IO(IoAppReadiness.hookInstalled(IoAppReadiness.currentMainFrames())).flatMap(installed =>
      if installed then IO.unit else IO.sleep(5.millis) >> hookInstalled
    )

  def run(args: List[String]): IO[ExitCode] =
    args.headOption match
      case Some("signal") =>
        IO(watchdog.installSignalDump(seconds("child.dumpAfterSeconds").getOrElse(8.seconds), report)) >>
          stuckRelease.use(_ => hookInstalled >> ready >> IO.never)
      case Some("signal-stuck-hook") =>
        IO(
          watchdog.installSignalDump(
            seconds("child.dumpAfterSeconds").getOrElse(8.seconds),
            report,
            seconds("child.signalHaltSeconds").getOrElse(ShutdownWatchdog.SignalHaltAfter)
          )
        ) >>
          IO(Runtime.getRuntime.addShutdownHook(stuckHook)) >> hookInstalled >> ready >> IO.never
      case Some("quit-persisted-stuck") =>
        // The editor's own quit: persisted, then the window is released and never finishes, so the editor never
        // reaches "shutdown complete".
        com.serenity.app.AppRuntime
          .afterQuitConfirmed(
            IO.unit,
            watchdog.armHalt(2.seconds, ShutdownWatchdog.HaltExitCode, report),
            ready >> ShutdownTrace.step("stuck window")(IO.never)
          )
          .as(ExitCode.Success)
      case Some("quit-stuck") =>
        watchdog.armHalt(2.seconds, ShutdownWatchdog.HaltExitCode, report) >>
          stuckRelease.use(_ => ready).as(ExitCode.Success)
      case Some("quit-clean") =>
        watchdog.armHalt(2.seconds, ShutdownWatchdog.HaltExitCode, report) >>
          Resource.unit[IO].use(_ => ready).as(ExitCode.Success)
      case Some("disarmed") =>
        watchdog.armHalt(1.second, ShutdownWatchdog.HaltExitCode, report) >> watchdog.disarm >>
          ready >> IO.sleep(3.seconds).as(ExitCode.Success)
      case Some("native-finished") =>
        // `print` without a newline stays in System.out's buffer, so it reaches the spec only if the ending flushes.
        IO(StuckNativeExit.install()) >>
          ProcessEnding.natively(ready >> IO(System.out.print("LAST WORDS")).as(ExitCode.Success))
      case Some("native-signal") =>
        IO(StuckNativeExit.install()) >> ProcessEnding.natively(hookInstalled >> ready >> IO.never)
      case Some("native-quit-stuck") =>
        IO(StuckNativeExit.install()) >> watchdog.armHalt(2.seconds, ShutdownWatchdog.HaltExitCode, report) >>
          stuckRelease.use(_ => ready).as(ExitCode.Success)
      case Some("native-recording") =>
        ProcessEnding.natively(ready.as(ExitCode.Success))
      case other => IO.raiseError(new IllegalArgumentException(s"unknown mode $other"))
