package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.std.Dispatcher
import cats.syntax.all.*
import com.serenity.frontend.{FrontendRuntime, PresentedFrameTracker}
import com.serenity.state.manager.{Model, RuntimeLifecycle}
import com.serenity.state.models.AppState

/** The full-frame render the loops paint with, telling the state manager which model is on screen after each frame
  * (#3225): as soon as it is painted for a frontend whose frame is on screen then, or once the window presents it. A
  * frame's model is reported only while it is still the latest; a later frame reports the one that replaced it. The
  * state a frame drew is on screen whatever was committed since, and clicks aim at it (#3297).
  */
private[app] object PresentedFrames:

  def reportingRender(
    runtime: FrontendRuntime,
    lifecycle: RuntimeLifecycle,
    getModel: IO[Model],
    dispatcher: Dispatcher[IO]
  ): IO[FrontendRuntime.RenderFn] =
    for
      onScreen <- IO(new AtomicReference(Option.empty[AppState]))
      showing = (state: AppState) => onScreen.set(Some(state))
      _ <- lifecycle.followScreen(IO(onScreen.get))
      (drawn, latest) <- runtime.framePresenting match
        case None => IO.pure(((state: AppState) => IO(showing(state)), lifecycle.framePresented))
        case Some(frames) =>
          IO {
            val states  = PresentedFrameTracker[AppState]()
            val commits = PresentedFrameTracker[Long]()
            frames.onPresented { shown =>
              states.shown(shown).foreach(showing)
              commits.shown(shown).foreach(count => dispatcher.unsafeRunAndForget(lifecycle.framePresented(count)))
            }
            (
              (state: AppState) => IO(states.published(frames.published, state).foreach(showing)),
              (count: Long) =>
                IO(commits.published(frames.published, count)).flatMap(_.traverse_(lifecycle.framePresented))
            )
          }
    yield (state, caretVisible, caretColor, damage, caches) =>
      runtime.renderFull(state, caretVisible, caretColor, damage, caches) >>
        drawn(state) >>
        getModel.flatMap(model => IO.whenA(model.app eq state)(latest(model.commits)))
