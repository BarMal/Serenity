package com.serenity.app

import cats.effect.IO
import cats.effect.std.Dispatcher
import cats.syntax.all.*
import com.serenity.frontend.{FrontendRuntime, PresentedCommits}
import com.serenity.state.manager.StateManager

/** The full-frame render the loops paint with, telling the state manager which model is on screen after each frame
  * (#3225): as soon as it is painted for a frontend whose frame is on screen then, or once the window presents it. A
  * frame is reported only while the model it drew is still the latest; a later frame reports the one that replaced it.
  */
private[app] object PresentedFrames:

  def reportingRender(
    runtime: FrontendRuntime,
    stateManager: StateManager,
    dispatcher: Dispatcher[IO]
  ): IO[FrontendRuntime.RenderFn] =
    val presented = stateManager.runtimeLifecycle.framePresented
    runtime.framePresenting
      .fold(IO.pure(presented)) { frames =>
        IO {
          val tracker = PresentedCommits()
          frames.onPresented(shown =>
            tracker.shown(shown).foreach(commits => dispatcher.unsafeRunAndForget(presented(commits)))
          )
          (commits: Long) => IO(tracker.published(frames.published, commits)).flatMap(_.traverse_(presented))
        }
      }
      .map(report =>
        (state, caretVisible, caretColor, damage, caches) =>
          runtime.renderFull(state, caretVisible, caretColor, damage, caches) >>
            stateManager.getModel.flatMap(model => if model.app eq state then report(model.commits) else IO.unit)
      )
