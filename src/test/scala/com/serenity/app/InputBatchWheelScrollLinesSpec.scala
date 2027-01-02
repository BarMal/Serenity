package com.serenity.app

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.config.AppConfig
import com.serenity.config.AppConfigOps.withWheelScrollLines
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.{InputRouter, PendingInput, SystemClipboard}
import com.serenity.keystroke.events.{Event, InsertChar}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.Damage
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import fs2.{Chunk, Stream}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** `editor.wheel_scroll_lines` changed while the editor runs reaches the wheel on the next input, not the next launch.
  */
class InputBatchWheelScrollLinesSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val logger = LoggerFactory[IO].getLogger(using LoggerName("InputBatchWheelScrollLinesSpec"))

  "An input batch" should "hand the router the wheel scroll lines of the config it was applied against" in {
    val program =
      for
        stateManager <- acquire(
          StateManager(
            logger,
            dictionaryCache = SharedDictionary.default,
            layoutMeasurerFor = TestMeasure.layoutMeasurerFor
          )
        )
        router          <- InputRouter.create[IO, Event](new TextEntryTranslator(AppConfig.default))
        cursorVisible   <- Ref.of[IO, Boolean](true)
        translatorCache <- Ref.of[IO, Option[AppRuntimeRenderLoops.FocusedTranslatorCacheEntry]](None)
        context = AppRuntimeRenderLoops.InputBatchContext(
          stateManager,
          router,
          SystemClipboard.infallible[IO](read = IO.pure(None), write = _ => IO.unit),
          IO.unit,
          cursorVisible,
          (_: Damage) => IO.unit,
          translatorCache,
          FrameTimings()
        )
        _ <- stateManager.updateState(state =>
          state.copy(persisted = state.persisted.copy(config = state.persisted.config.withWheelScrollLines(7)))
        )
        _ <- Stream
          .emit(Chunk.singleton(PendingInput.Ready(InsertChar('a'))))
          .through(AppRuntimeRenderLoops.inputBatchPhase(context))
          .compile
          .drain
      yield router.wheelScrollLines

    program.unsafeRunSync() shouldBe 7
  }
