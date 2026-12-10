package com.serenity

import scala.concurrent.duration.*

import cats.effect.std.Dispatcher
import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.app.AppRuntime
import com.serenity.rope.Balance
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{Logger, LoggerFactory}

class AppRuntimeCallbackBridgeSpec extends AnyFlatSpec with Matchers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  final private case class LogEntry(level: String, message: String, error: Option[Throwable])

  private class RecordingLogger(ref: Ref[IO, Vector[LogEntry]]) extends Logger[IO]:
    private def record(level: String, message: String, error: Option[Throwable]): IO[Unit] =
      ref.update(_ :+ LogEntry(level, message, error))

    override def error(t: Throwable)(message: => String): IO[Unit] = record("error", message, Some(t))
    override def warn(t: Throwable)(message: => String): IO[Unit]  = record("warn", message, Some(t))
    override def info(t: Throwable)(message: => String): IO[Unit]  = record("info", message, Some(t))
    override def debug(t: Throwable)(message: => String): IO[Unit] = record("debug", message, Some(t))
    override def trace(t: Throwable)(message: => String): IO[Unit] = record("trace", message, Some(t))
    override def error(message: => String): IO[Unit]               = record("error", message, None)
    override def warn(message: => String): IO[Unit]                = record("warn", message, None)
    override def info(message: => String): IO[Unit]                = record("info", message, None)
    override def debug(message: => String): IO[Unit]               = record("debug", message, None)
    override def trace(message: => String): IO[Unit]               = record("trace", message, None)

  private def awaitLogEntry(
    logs: Ref[IO, Vector[LogEntry]],
    matches: LogEntry => Boolean,
    attempts: Int = 40
  ): IO[Option[LogEntry]] =
    def loop(remaining: Int): IO[Option[LogEntry]] =
      logs.get.flatMap { entries =>
        entries.find(matches) match
          case found @ Some(_) => IO.pure(found)
          case None if remaining <= 0 =>
            IO.pure(None)
          case None =>
            IO.sleep(25.millis) >> loop(remaining - 1)
      }
    loop(attempts)

  "AppRuntime" should "log resize callback failures from the runtime bridge" in {
    val program = Dispatcher.parallel[IO].use { dispatcher =>
      for
        logs <- Ref.of[IO, Vector[LogEntry]](Vector.empty)
        given Logger[IO] = new RecordingLogger(logs)
        callback = AppRuntime.resizeCallbackBridge(
          IO.raiseError(new RuntimeException("resize signal failed")),
          dispatcher
        )
        _ <- IO(callback())
        failure <- awaitLogEntry(
          logs,
          _.message.contains("[RUNTIME] resize callback failed")
        )
      yield
        failure.map(_.message) shouldBe defined
        failure.flatMap(_.error).map(_.getMessage) should contain("resize signal failed")
    }

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }

  it should "no-op safely when a resize callback fires after the dispatcher has shut down" in {
    // WINCH can arrive during shutdown, after the runtime's Dispatcher is closed. unsafeRunAndForget then throws
    // "Dispatcher already closed" synchronously onto the AWT/pump thread -- before the effect's own error handler runs
    // -- and CrashReporter logs it. The bridge must absorb that late callback rather than raise.
    val program = for
      logs <- Ref.of[IO, Vector[LogEntry]](Vector.empty)
      given Logger[IO] = new RecordingLogger(logs)
      closedDispatcher <- Dispatcher.parallel[IO].use(IO.pure)
      signalled        <- Ref.of[IO, Boolean](false)
      callback = AppRuntime.resizeCallbackBridge(signalled.set(true), closedDispatcher)
      thrown  <- IO(callback()).attempt
      entries <- logs.get
      ran     <- signalled.get
    yield
      thrown shouldBe Right(())
      ran shouldBe false
      entries.exists(_.message.contains("[RUNTIME] resize callback failed")) shouldBe false

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }

  it should "no-op safely when a focus callback fires after the dispatcher has shut down" in {
    val program = for
      logs <- Ref.of[IO, Vector[LogEntry]](Vector.empty)
      given Logger[IO] = new RecordingLogger(logs)
      closedDispatcher <- Dispatcher.parallel[IO].use(IO.pure)
      windowFocused    <- fs2.concurrent.SignallingRef.of[IO, Boolean](true)
      cursorVisible    <- Ref.of[IO, Boolean](true)
      requested        <- Ref.of[IO, Boolean](false)
      callback = AppRuntime.focusCallbackBridge(
        windowFocused,
        cursorVisible,
        requested.set(true),
        closedDispatcher
      )
      thrown  <- IO(callback(false)).attempt
      entries <- logs.get
      ran     <- requested.get
    yield
      thrown shouldBe Right(())
      ran shouldBe false
      entries.exists(_.message.contains("[RUNTIME] focus callback failed")) shouldBe false

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }
