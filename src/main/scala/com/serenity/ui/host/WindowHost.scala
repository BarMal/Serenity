package com.serenity.ui.host

import scala.annotation.unused

import cats.effect.{IO, Resource}
import com.serenity.app.TrialHost
import com.serenity.config.MenuBarMode
import com.serenity.diagnostics.FrameTimings
import com.serenity.frontend.{FramePresenting, FrontendRuntime}
import com.serenity.input.{ImeDiagnostics, InputHandler, InputRouter, SystemClipboard}
import com.serenity.io.{ExternalBrowser, FileDialog, FileDialogSelection}
import com.serenity.keystroke.events.Event
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.SurfaceView

/** What an input handler is built over, apart from the router it feeds. */
final case class InputSettings(
    metrics: () => CellMetrics,
    uiMetrics: () => CellMetrics,
    wheelScrollLines: () => Int,
    frameTimings: FrameTimings,
    imeDiagnostics: Option[ImeDiagnostics.Sink]
)

/** The window the GUI runs in, by capability: what its surface is, how the window is controlled, and the input, menus
  * and dialogs that belong to the window system it lives in. The application is written against this; a window system
  * provides it, along with a painter for its frames.
  */
trait WindowHost:
  def control: WindowControl

  /** What the application reads of the window's surface. */
  def view: SurfaceView

  /** The handler for the window's keyboard, mouse and input-method events, feeding `router`. */
  def inputHandler(router: InputRouter[IO, Event], settings: InputSettings): IO[InputHandler[IO]]

  /** Queues one typed character as if it had been typed in the window, for the start-up probe (#2420), which has no
    * window focus to type into. A window system that cannot do this fails, and the probe reports that.
    */
  def typeCharacter(@unused char: Char): IO[Unit] =
    IO.raiseError(new UnsupportedOperationException("This window host cannot inject a typed character."))

  /** Queues one page-down key as if it had been pressed in the window, for the renderer trial (#2618). A window system
    * that cannot do this fails, and the trial reports that.
    */
  def pressPageDown: IO[Unit] =
    IO.raiseError(new UnsupportedOperationException("This window host cannot inject a page-down key."))

  /** Queues an escape key as if it had been pressed in the window, for the renderer trial (#2618), to dismiss the
    * notice a safe-mode start shows, which would otherwise take the trial's keys.
    */
  def pressEscape: IO[Unit] =
    IO.raiseError(new UnsupportedOperationException("This window host cannot inject an escape key."))

  /** Queues the toggle-theme command as if it had been run in the window, for the renderer trial (#2618). */
  def toggleTheme: IO[Unit] =
    IO.raiseError(new UnsupportedOperationException("This window host cannot inject the toggle-theme command."))

  /** What the renderer trial (#2618) drives and reads in this window, or `None` for a window system it cannot run in.
    */
  def trial: Option[TrialHost] = None

  /** The menu bar for `mode`, or `None` when this window system shows none. */
  def menus(mode: MenuBarMode): Option[FrontendRuntime.MenuHost => Resource[IO, Unit]]

  /** The dialogs for choosing files, or `None` for a window system without them: the application then shows its own
    * forms.
    */
  def fileDialog(selection: FileDialogSelection.Decision): Option[FileDialog]

  /** The window system's own clipboard, or `None` for one without: the application then picks the OS's. */
  def clipboard: Option[SystemClipboard[IO]] = None

  /** The window system's own primary selection (#3143), offered beside its [[clipboard]] and used only with it, or
    * `None` for one without.
    */
  def primarySelection: Option[SystemClipboard[IO]] = None

  /** How the window system opens a URL in the desktop's browser, or `None` for one without: the application then uses
    * the OS's own way.
    */
  def urlOpener: Option[ExternalBrowser.Opener] = None

  /** How this window tells which published frames it has presented, or `None` when a frame is on screen once it is
    * painted (#3225).
    */
  def framePresenting: Option[FramePresenting] = None

  /** Runs a task on the thread the window system delivers its events on. */
  def eventThread(task: Runnable): Unit

  /** What the window system still holds at `moment`, as log lines for a quit that has not finished (#2507). It is read
    * from the watchdog's thread and must not wait for the event thread.
    */
  def shutdownState(moment: String): List[String]
