package com.serenity.frontend

import cats.effect.{IO, Resource}
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.{InputHandler, InputRouter}
import com.serenity.keystroke.events.Event
import com.serenity.state.manager.{Model, RenderCaches}
import com.serenity.state.models.{AppState, Damage, PointerShape}
import com.serenity.ui.color.RenderColor

object FrontendRuntime:

  /** Paints one frame: the current state, whether the caret is visible this tick, the caret's colour override (if any),
    * the damage accumulated since the last frame, and the `RenderCaches` instance to paint with. Owned here rather than
    * inline in `AppRuntime` because it is exactly the shape
    * [[FrontendRuntime.renderFull]]/[[FrontendRuntime.renderCursorOnly]] share -- moved from `AppRuntime.RenderFn`
    * alongside the rest of this issue's remaining #1669 scope. `RenderCaches` itself stays a call-time argument rather
    * than something closed over when a concrete `FrontendRuntime` is built (`Main.runGui`/`TuiRuntime.run`, both before
    * the owning `StateManager` -- and so its `RenderCaches` -- exists): `AppRuntimeRenderLoops` supplies it from
    * `stateManager.renderCaches` at each call.
    */
  type RenderFn =
    (
      AppState,
      Boolean,
      Option[RenderColor],
      Damage,
      RenderCaches
    ) => IO[Unit]

  /** Draws into a surface that is never presented, so the startup warm-up can exercise the renderer without touching
    * the visible frame.
    */
  final case class OffscreenFrames(
      full: (AppState, Damage, RenderCaches) => IO[Unit],
      cursorOnly: (AppState, RenderCaches) => IO[Unit]
  )

  /** What a frontend's menus need of the running application: the model to read when one opens, and a way to run an
    * effect from a UI callback that is not itself inside the runtime.
    */
  /** What a window's menu bar works through: the model to read, a way to run work off its own thread, and the app's
    * events, for a window that tells the application something about its menus.
    */
  final case class MenuHost(readModel: IO[Model], runAsync: IO[Unit] => Unit, applyEvent: Event => IO[Unit])

/** The rendering/input bundle a concrete launch builds once its real Swing or terminal resource is acquired
  * (`Main.runGui`/`TuiRuntime.run`), and `AppRuntime.run` takes to get its rendering and input behaviour from -- issue
  * #1669's remaining scope: `AppRuntime.run` used to take `makeInputHandler`/`renderFull`/`renderCursorOnly` as three
  * separately-threaded closures alongside a `Frontend` that only supplied `capabilities`/`logRouting`/
  * `cursorIdleInterval`. This is that ownership transfer.
  *
  * Deliberately its own type rather than three more members on [[Frontend]] itself: `GuiFrontend`'s `capabilities`/
  * `logRouting`/`cursorIdleInterval` are cheap, stateless facts read throughout the test suite (`FrontendSpec`,
  * `AppRuntimeCursorCadenceSpec`, `AppRuntimeFocusIdleSpec`, `AppRuntimeIdleCursorRenderSpec`) via the bare
  * `GuiFrontend` singleton, with no session ever constructed -- that is exactly why `GuiFrontend` is a `case object`
  * and `TuiFrontend`'s own extra field (`keyboardFidelityTier`) is cheap session-negotiated *data*, not a live
  * resource. A real render/input session instead closes over a genuinely live `SwingWindow` or `TerminalShell` that
  * only exists once `Main.runGui`/`TuiRuntime.run` have acquired it inside their own `Resource.use` block, so putting
  * these three members directly on `Frontend` would force `GuiFrontend` to stop being a reusable stateless singleton --
  * turning every one of those call sites into either a real Swing window construction or a `Frontend` instance carrying
  * closures nobody uses. Bundling them separately keeps `Frontend` cheap and keeps this bundle exactly as effectful and
  * exactly as session-scoped as the resources it closes over.
  *
  * `eventThread` runs a task on the window's event thread, and is `None` when there is none to be late. The
  * frame-timing report posts a no-op through it to measure how long that thread keeps what it is sent waiting (#2489).
  *
  * `framePresenting` is how a window that presents on its own thread tells which frames are on screen; `None` when a
  * frame is on screen once its paint returns (#3225).
  */
final case class FrontendRuntime(
    inputHandler: InputRouter[IO, Event] => IO[InputHandler[IO]],
    renderFull: FrontendRuntime.RenderFn,
    renderCursorOnly: FrontendRuntime.RenderFn,
    frameTimings: FrameTimings = FrameTimings(),
    offscreenFrames: Option[Resource[IO, FrontendRuntime.OffscreenFrames]] = None,
    menus: Option[FrontendRuntime.MenuHost => Resource[IO, Unit]] = None,
    applyPointerShape: PointerShape => IO[Unit] = _ => IO.unit,
    eventThread: Option[Runnable => Unit] = None,
    framePresenting: Option[FramePresenting] = None
):

  def menuResource(
    readModel: IO[Model],
    runAsync: IO[Unit] => Unit,
    applyEvent: Event => IO[Unit]
  ): Resource[IO, Unit] =
    menus.fold(Resource.unit[IO])(_(FrontendRuntime.MenuHost(readModel, runAsync, applyEvent)))
