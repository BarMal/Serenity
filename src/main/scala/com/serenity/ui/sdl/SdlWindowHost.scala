package com.serenity.ui.sdl

import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import com.serenity.app.TrialHost
import com.serenity.command.CommandId
import com.serenity.command.menu.MenuDispatch
import com.serenity.config.MenuBarMode
import com.serenity.frontend.FrontendRuntime
import com.serenity.input.{InputHandler, InputRouter}
import com.serenity.io.{FileDialog, FileDialogSelection}
import com.serenity.keystroke.events.Event
import com.serenity.ui.host.{InputSettings, WindowHost}
import com.serenity.ui.renderer.SurfaceView

/** An SDL window as a [[WindowHost]] (#2380). SDL has no menu bar, so the application shows its own; file dialogs are
  * SDL's, and where SDL cannot show one the application shows its own form.
  */
final class SdlWindowHost private (
    window: SdlGlWindow,
    val control: SdlWindowControl,
    handler: Deferred[IO, SdlInputHandler]
) extends WindowHost:

  def view: SurfaceView = control.surface

  def inputHandler(router: InputRouter[IO, Event], settings: InputSettings): IO[InputHandler[IO]] =
    SdlInputHandler(
      window.events,
      router,
      SdlInputTranslation.Settings(
        settings.metrics,
        settings.uiMetrics,
        settings.wheelScrollLines,
        SdlKeyGestures.Settings.of(router)
      ),
      SdlInputTimings(settings.frameTimings, () => window.clockNanos)
    ).flatTap(handler.complete(_).void).widen

  override def typeCharacter(char: Char): IO[Unit] = queued(_.pushText(char.toString))
  override def pressPageDown: IO[Unit]             = pressed("SDLK_PAGEDOWN")
  override def pressEscape: IO[Unit]               = pressed("SDLK_ESCAPE")

  override def toggleTheme: IO[Unit] =
    handler.get.flatMap(_.submit(MenuDispatch.eventFor(CommandId("toggle-theme"))))

  override def trial: Option[TrialHost] = Some(SdlTrialHost(window, control, this))

  def menus(mode: MenuBarMode): Option[FrontendRuntime.MenuHost => Resource[IO, Unit]] = None

  /** SDL's own dialogs whatever `selection` says: it chooses between Swing's and AWT's, and SDL shows neither. */
  def fileDialog(selection: FileDialogSelection.Decision): Option[FileDialog] = Some(SdlFileDialogs(window))

  def eventThread(task: Runnable): Unit = window.post(_ => task.run())

  def shutdownState(moment: String): List[String] = List(s"[SHUTDOWN] sdl $moment: ${window.threadState}")

  private def pressed(key: String): IO[Unit] =
    val code = SdlLayouts.keycode(key)
    queued(sdl => sdl.pushKey(down = true, code, 0).flatMap(_ => sdl.pushKey(down = false, code, 0)))

  /** Puts an event on SDL's own queue, so it comes back the way a real one does. */
  private def queued(push: Sdl => Either[SdlError, Unit]): IO[Unit] =
    window.onSdlThread(push).flatMap(_.leftMap(error => new IllegalStateException(error.describe)).liftTo[IO])

object SdlWindowHost:

  def apply(window: SdlGlWindow, control: SdlWindowControl): IO[SdlWindowHost] =
    Deferred[IO, SdlInputHandler].map(new SdlWindowHost(window, control, _))
