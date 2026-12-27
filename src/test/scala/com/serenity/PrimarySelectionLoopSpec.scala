package com.serenity

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.app.AppRuntimeRenderLoops
import com.serenity.config.AppConfig
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.{InputRouter, PendingInput, PrimarySelectionExport, PrimarySelectionLink, SystemClipboard}
import com.serenity.keystroke.events.{Event, InsertChar, MouseButton, MouseClick, ResizeEvent, SelectAll}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.{BufferId, Damage, PaneId}
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import fs2.{Chunk, Stream}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{Logger, LoggerFactory, LoggerName}

/** The primary selection as the input loop drives it (#3143): every applied batch offers what is selected, a middle
  * click pastes it, and writing it once it settles is a side effect only -- it never asks for a frame.
  */
class PrimarySelectionLoopSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]
  given Logger[IO]        = LoggerFactory[IO].getLogger(using LoggerName("PrimarySelectionLoopSpec"))

  private def typed(text: String): List[PendingInput] =
    text.toList.map(char => PendingInput.Ready(InsertChar(char)))

  private def ready(events: Event*): List[PendingInput] = events.toList.map(PendingInput.Ready(_))

  private val idle = SystemClipboard.infallible[IO](read = IO.pure(None), write = _ => IO.unit)

  final private case class Run(stateManager: StateManager, bufferId: BufferId, damages: Ref[IO, Int])

  private def inEditor[A](link: PrimarySelectionLink, primaryOn: Boolean = true)(
    body: (Run, List[List[PendingInput]] => IO[Unit]) => IO[A]
  ): A =
    (for
      stateManager <- acquire(
        StateManager(
          summon[Logger[IO]],
          dictionaryCache = SharedDictionary.default,
          initialConfig = com.serenity.ChromeOn.config,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      bufferId <- stateManager.createBuffer("", None)
      _        <- stateManager.setBufferForPane(PaneId(0), bufferId)
      _        <- stateManager.applyEvent(ResizeEvent(ViewportSize(80, 24)))
      _ <- stateManager.updateState(state =>
        state.copy(persisted =
          state.persisted.copy(config =
            state.persisted.config
              .copy(inputConfig = state.persisted.config.inputConfig.copy(primarySelection = primaryOn))
          )
        )
      )
      damages         <- Ref.of[IO, Int](0)
      router          <- InputRouter.create[IO, Event](new TextEntryTranslator(AppConfig.default))
      cursorVisible   <- Ref.of[IO, Boolean](true)
      translatorCache <- Ref.of[IO, Option[AppRuntimeRenderLoops.FocusedTranslatorCacheEntry]](None)
      context = AppRuntimeRenderLoops.InputBatchContext(
        stateManager,
        router,
        SystemClipboard.infallible[IO](read = IO.pure(None), write = _ => IO.unit),
        IO.unit,
        cursorVisible,
        (_: Damage) => damages.update(_ + 1),
        translatorCache,
        FrameTimings(),
        primarySelection = link
      )
      apply = (batches: List[List[PendingInput]]) =>
        Stream.emits(batches.map(Chunk.from)).through(AppRuntimeRenderLoops.inputBatchPhase(context)).compile.drain
      result <- body(Run(stateManager, bufferId, damages), apply)
    yield result).unsafeRunSync()

  "An applied batch" should "offer the selection it leaves for the primary selection" in {
    val offered = Ref.unsafe[IO, Vector[String]](Vector.empty)
    inEditor(PrimarySelectionLink(Some(idle), text => offered.update(_ :+ text))) { (_, apply) =>
      apply(List(typed("ab"), ready(SelectAll)))
    }
    offered.get.unsafeRunSync() shouldBe Vector("ab")
  }

  it should "offer nothing when the host has no primary selection" in {
    val offered = Ref.unsafe[IO, Vector[String]](Vector.empty)
    inEditor(PrimarySelectionLink(None, text => offered.update(_ :+ text))) { (_, apply) =>
      apply(List(typed("ab"), ready(SelectAll)))
    }
    offered.get.unsafeRunSync() shouldBe Vector.empty
  }

  it should "offer nothing when the selection did not change" in {
    val offered = Ref.unsafe[IO, Vector[String]](Vector.empty)
    inEditor(PrimarySelectionLink(Some(idle), text => offered.update(_ :+ text))) { (_, apply) =>
      apply(List(typed("ab"), ready(SelectAll), ready(SelectAll)))
    }
    offered.get.unsafeRunSync() shouldBe Vector("ab")
  }

  "A middle click" should "paste the primary selection where it lands" in {
    val primary = SystemClipboard.infallible[IO](read = IO.pure(Some("XY")), write = _ => IO.unit)
    val content = inEditor(PrimarySelectionLink(Some(primary), _ => IO.unit)) { (run, apply) =>
      apply(List(typed("abc"), ready(MouseClick(6, 2, button = MouseButton.Middle)))) >>
        run.stateManager.getCurrentState.map(_.persisted.buffers(run.bufferId).document.content.collect())
    }
    content shouldBe "aXYbc"
  }

  "With the setting off" should "neither offer the selection nor paste on a middle click" in {
    val offered = Ref.unsafe[IO, Vector[String]](Vector.empty)
    val primary = SystemClipboard.infallible[IO](read = IO.pure(Some("XY")), write = _ => IO.unit)
    val content = inEditor(PrimarySelectionLink(Some(primary), text => offered.update(_ :+ text)), primaryOn = false) {
      (run, apply) =>
        apply(List(typed("abc"), ready(SelectAll), ready(MouseClick(6, 2, button = MouseButton.Middle)))) >>
          run.stateManager.getCurrentState.map(_.persisted.buffers(run.bufferId).document.content.collect())
    }
    (content, offered.get.unsafeRunSync()) shouldBe ("abc", Vector.empty)
  }

  "Writing the primary selection once it settles" should "not ask for a frame or change the state" in {
    val written = Ref.unsafe[IO, Vector[String]](Vector.empty)
    val write: String => IO[Either[com.serenity.input.ClipboardFailure, Unit]] =
      text => written.update(_ :+ text).as(Right(()))
    val (framesBefore, framesAfter, stateBefore, stateAfter, writes) =
      PrimarySelectionExport
        .resource(write)
        .use { exporter =>
          IO(inEditor(PrimarySelectionLink(Some(idle), exporter.offer)) { (run, apply) =>
            for
              _            <- apply(List(typed("ab"), ready(SelectAll)))
              framesBefore <- run.damages.get
              stateBefore  <- run.stateManager.getCurrentState
              _ <- (IO.sleep(10.millis) >> written.get.map(_.nonEmpty)).iterateUntil(identity).timeout(5.seconds)
              _ <- IO.sleep(50.millis)
              framesAfter <- run.damages.get
              stateAfter  <- run.stateManager.getCurrentState
              writes      <- written.get
            yield (framesBefore, framesAfter, stateBefore, stateAfter, writes)
          })
        }
        .unsafeRunSync()

    writes shouldBe Vector("ab")
    framesAfter shouldBe framesBefore
    // Language-service results (spelling) land on their own fiber whenever they finish, so they are left out.
    stateAfter.copy(runtime = stateAfter.runtime.copy(languageService = stateBefore.runtime.languageService)) shouldBe
      stateBefore
  }
