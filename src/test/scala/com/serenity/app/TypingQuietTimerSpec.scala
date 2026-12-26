package com.serenity.app

import scala.concurrent.duration.*

import cats.effect.std.Supervisor
import cats.effect.unsafe.implicits.global
import cats.effect.{Fiber, IO, Ref}
import com.serenity.config.{AppConfig, SpellCheckConfig, StatusLinePlacement}
import com.serenity.input.{InputRouter, PendingInput, SystemClipboard}
import com.serenity.keystroke.events.{Event, InsertChar}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.models.{AppState, Damage, TypingActivity}
import com.serenity.testkit.VirtualTime.runVirtual
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import fs2.{Chunk, Stream}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** The typing quiet window ends on its own timer, not on a render-loop animation tick: after the last typed character
  * the window runs out and the expiry commit fires exactly once, however many keystrokes extended it on the way.
  */
class TypingQuietTimerSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private def typing(untilNanos: Long): AppState =
    val state = AppState.initial
    state.copy(runtime = state.runtime.copy(typingActivity = TypingActivity(Some(untilNanos))))

  private val settled: AppState = AppState.initial

  private def withTimer[A](use: (TypingQuietTimer, Ref[IO, Int]) => IO[A]): A =
    runVirtual(
      Supervisor[IO](await = false).use { supervisor =>
        for
          expiries <- Ref.of[IO, Int](0)
          timer    <- TypingQuietTimer.create(supervisor, expiries.update(_ + 1))
          result   <- use(timer, expiries)
        yield result
      }
    )

  private def commitTyping(timer: TypingQuietTimer, before: AppState): IO[AppState] =
    IO.monotonic.flatMap { now =>
      val after = typing(now.toNanos + TypingActivity.QuietWindow.toNanos)
      timer.onCommit(before, after).as(after)
    }

  "TypingQuietTimer" should "expire typing activity once the quiet window runs out" in {
    val expiries = withTimer { (timer, expiries) =>
      for
        _      <- commitTyping(timer, settled)
        before <- IO.sleep(TypingActivity.QuietWindow - 1.milli) >> expiries.get
        after  <- IO.sleep(2.millis) >> expiries.get
      yield (before, after)
    }

    expiries shouldBe (0, 1)
  }

  it should "push expiry back when another character is typed inside the window" in {
    val expiries = withTimer { (timer, expiries) =>
      for
        first    <- commitTyping(timer, settled)
        _        <- IO.sleep(300.millis)
        _        <- commitTyping(timer, first)
        atFirst  <- IO.sleep(250.millis) >> expiries.get
        atSecond <- IO.sleep(300.millis) >> expiries.get
      yield (atFirst, atSecond)
    }

    expiries shouldBe (0, 1)
  }

  private def countingSupervisor(inner: Supervisor[IO], started: Ref[IO, Int]): Supervisor[IO] =
    new Supervisor[IO]:
      def supervise[A](fa: IO[A]): IO[Fiber[IO, Throwable, A]] = started.update(_ + 1) >> inner.supervise(fa)

  private def keysTypedFiveMillisApart(timer: TypingQuietTimer, keys: Int): IO[Unit] =
    def loop(remaining: Int, before: AppState): IO[Unit] =
      if remaining == 0 then IO.unit
      else commitTyping(timer, before).flatMap(after => IO.sleep(5.millis) >> loop(remaining - 1, after))
    loop(keys, settled)

  it should "start no fiber for a keystroke, however many extend the window (#1928)" in {
    val (fibers, expiries) =
      runVirtual(
        Supervisor[IO](await = false).use { inner =>
          for
            started  <- Ref.of[IO, Int](0)
            expiries <- Ref.of[IO, Int](0)
            timer    <- TypingQuietTimer.create(countingSupervisor(inner, started), expiries.update(_ + 1))
            _        <- keysTypedFiveMillisApart(timer, 200)
            _        <- IO.sleep(TypingActivity.QuietWindow + 10.millis)
            fibers   <- started.get
            seen     <- expiries.get
          yield (fibers, seen)
        }
      )

    fibers should be <= 1
    expiries shouldBe 1
  }

  it should "end a second burst typed after the first one expired" in {
    val expiries = withTimer { (timer, expiries) =>
      for
        _    <- keysTypedFiveMillisApart(timer, 20)
        _    <- IO.sleep(TypingActivity.QuietWindow + 10.millis)
        _    <- keysTypedFiveMillisApart(timer, 20)
        _    <- IO.sleep(TypingActivity.QuietWindow + 10.millis)
        seen <- expiries.get
      yield seen
    }

    expiries shouldBe 2
  }

  it should "stay idle for commits that do not change typing activity" in {
    val expiries =
      withTimer((timer, expiries) => timer.onCommit(settled, settled) >> IO.sleep(2.seconds) >> expiries.get)

    expiries shouldBe 0
  }

  it should "not arm again when typing activity ends" in {
    val expiries =
      withTimer((timer, expiries) => timer.onCommit(typing(1L), settled) >> IO.sleep(2.seconds) >> expiries.get)

    expiries shouldBe 0
  }

  it should "end a real typing burst through the state manager once the window has passed" in {
    val burstEnded =
      runVirtual(
        Supervisor[IO](await = false)
          .use { supervisor =>
            for
              sm <- acquire(
                StateManager(
                  LoggerFactory[IO].getLogger(using LoggerName("TypingQuietTimerSpec")),
                  initialConfig = noBackgroundAnalysis,
                  dictionaryCache = SharedDictionary.cacheFor(noBackgroundAnalysis),
                  layoutMeasurerFor = TestMeasure.layoutMeasurerFor
                )
              )
              timer  <- TypingQuietTimer.create(supervisor, TypingQuietTimer.expireIn(sm))
              _      <- sm.runtimeLifecycle.observeCommits(timer.onCommit(_, _))
              _      <- sm.applyEvent(InsertChar('a'))
              during <- sm.getCurrentState.map(_.runtime.typingActivity.isActive)
              _      <- IO.sleep(TypingActivity.QuietWindow + 500.millis)
              after  <- sm.getCurrentState.map(_.runtime.typingActivity.isActive)
            yield (during, after)
          }
      )

    burstEnded shouldBe (true, false)
  }

  // Spell check analyses in the background and commits its result, which these specs would count as typing activity.
  private val noBackgroundAnalysis: AppConfig = AppConfig.default.withSpellCheck(SpellCheckConfig(enabled = false))

  private val floatingStatusLine: AppState =
    val state = AppState.initial
    state.copy(persisted =
      state.persisted.copy(config = state.persisted.config.withStatusLinePlacement(StatusLinePlacement.Floating))
    )

  it should "repaint the floating status row when the quiet window expires" in {
    val typingNow =
      floatingStatusLine.copy(runtime = floatingStatusLine.runtime.copy(typingActivity = TypingActivity(Some(1L))))
    val expired = typingNow.copy(runtime = typingNow.runtime.copy(typingActivity = TypingActivity.idle))
    val damage =
      Ref
        .of[IO, Damage](Damage.Nothing)
        .flatMap(seen => AppRuntime.wakeRenderLoopOnCommit(d => seen.set(d))(typingNow, expired) >> seen.get)
        .unsafeRunSync()

    damage should not be Damage.Nothing
  }

  it should "emit that repaint damage when a real typing burst expires through the state manager" in {
    val emitted =
      runVirtual(
        Supervisor[IO](await = false)
          .use { supervisor =>
            for
              sm <- acquire(
                StateManager(
                  LoggerFactory[IO].getLogger(using LoggerName("TypingQuietTimerSpec")),
                  initialConfig = floatingStatusLine.persisted.config,
                  dictionaryCache = SharedDictionary.cacheFor(floatingStatusLine.persisted.config),
                  layoutMeasurerFor = TestMeasure.layoutMeasurerFor
                )
              )
              seen  <- Ref.of[IO, Vector[Damage]](Vector.empty)
              timer <- TypingQuietTimer.create(supervisor, TypingQuietTimer.expireIn(sm))
              wake = AppRuntime.wakeRenderLoopOnCommit(damage => seen.update(_ :+ damage))
              _ <- sm.runtimeLifecycle
                .observeCommits((before, after) => wake(before, after) >> timer.onCommit(before, after))
              _      <- sm.applyEvent(InsertChar('a'))
              during <- seen.get.map(_.size)
              _      <- IO.sleep(TypingActivity.QuietWindow + 500.millis)
              after  <- seen.get.map(_.size)
              hidden <- sm.getCurrentState.map(_.floatingStatusLineSurface.isEmpty)
            yield (during, after, hidden)
          }
      )

    val (during, after, _) = emitted
    after should be > during
  }

  it should "end a typing burst applied as an input batch, whose commits the commit observer never sees" in {
    val (during, after, observed) =
      runVirtual(
        Supervisor[IO](await = false)
          .use { supervisor =>
            for
              sm <- acquire(
                StateManager(
                  LoggerFactory[IO].getLogger(using LoggerName("TypingQuietTimerSpec")),
                  initialConfig = noBackgroundAnalysis,
                  dictionaryCache = SharedDictionary.cacheFor(noBackgroundAnalysis),
                  layoutMeasurerFor = TestMeasure.layoutMeasurerFor
                )
              )
              timer          <- TypingQuietTimer.create(supervisor, TypingQuietTimer.expireIn(sm))
              observedByWake <- Ref.of[IO, Int](0)
              _              <- sm.runtimeLifecycle.observeCommits((_, _) => observedByWake.update(_ + 1))
              router         <- InputRouter.create[IO, Event](new TextEntryTranslator(AppConfig.default))
              cursorVisible  <- Ref.of[IO, Boolean](true)
              cache          <- Ref.of[IO, Option[AppRuntimeRenderLoops.FocusedTranslatorCacheEntry]](None)
              context = AppRuntimeRenderLoops.InputBatchContext(
                sm,
                router,
                SystemClipboard.infallible[IO](read = IO.pure(None), write = _ => IO.unit),
                IO.unit,
                cursorVisible,
                _ => IO.unit,
                cache,
                com.serenity.diagnostics.FrameTimings(),
                observeBatch = timer.onCommit
              )
              _ <- Stream
                .emit(Chunk.from(List('a', 'b', 'c').map(char => PendingInput.Ready(InsertChar(char)))))
                .through(AppRuntimeRenderLoops.inputBatchPhase(context))
                .compile
                .drain
              during <- sm.getCurrentState.map(_.runtime.typingActivity.isActive)
              _      <- IO.sleep(TypingActivity.QuietWindow + 500.millis)
              after  <- sm.getCurrentState.map(_.runtime.typingActivity.isActive)
              seen   <- observedByWake.get
            yield (during, after, seen)
          }
      )

    (during, after, observed) shouldBe (true, false, 1)
  }
