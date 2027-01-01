package com.serenity.ui.sdl

import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import com.serenity.app.TrialHost
import com.serenity.command.CommandId
import com.serenity.command.menu.MenuDispatch
import com.serenity.config.MenuBarMode
import com.serenity.frontend.FrontendRuntime
import com.serenity.input.{InputHandler, InputRouter, SystemClipboard}
import com.serenity.io.{ExternalBrowser, FileDialog, FileDialogSelection}
import com.serenity.keystroke.events.Event
import com.serenity.ui.host.{InputSettings, WindowHost}
import com.serenity.ui.renderer.SurfaceView

/** An SDL window as a [[WindowHost]] (#2380). SDL has no menu bar, so the application shows its own; file dialogs are
  * SDL's, and where SDL cannot show one the application shows its own form. The clipboard is SDL's, where no other is
  * preferred, with its primary selection where the desktop has one, and URLs open the OS's own way.
  */
final class SdlWindowHost private (
    window: SdlGlWindow,
    val control: SdlWindowControl,
    handler: Deferred[IO, SdlInputHandler],
    videoDriver: Option[String]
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
        SdlKeyGestures.Settings.of(router),
        () => control.windowUnits
      ),
      SdlInputTimings(settings.frameTimings, () => window.clockNanos)
    ).flatTap(handler.complete(_).void).widen

  /** Sent from the caller's thread, so a key the renderer trial sends while the window is busy waits as real input does
    * and the wait counts.
    */
  override def typeCharacter(char: Char): IO[Unit] = window.pushText(char.toString)
  override def pressPageDown: IO[Unit]             = pressed("SDLK_PAGEDOWN")
  override def pressEscape: IO[Unit]               = pressed("SDLK_ESCAPE")

  override def toggleTheme: IO[Unit] =
    handler.get.flatMap(_.submit(MenuDispatch.eventFor(CommandId("toggle-theme"))))

  override def trial: Option[TrialHost] = Some(SdlTrialHost(window, control, this))

  // The bar follows `ui.menu_bar` from the config the application reads, so `mode` is not needed here.
  def menus(mode: MenuBarMode): Option[FrontendRuntime.MenuHost => Resource[IO, Unit]] =
    SdlMenuBar.forOs(
      System.getProperty("os.name", ""),
      Option.when(window.borderless)(SdlMenuBar.DrawnTitleBar(() => control.isMaximized, control.observeMaximized))
    )

  /** SDL's own dialogs whatever `selection` says: it chooses between Swing's and AWT's, and SDL shows neither. */
  def fileDialog(selection: FileDialogSelection.Decision): Option[FileDialog] = Some(SdlFileDialogs(window))

  override def clipboard: Option[SystemClipboard[IO]] = Some(SdlClipboard(window))

  override def primarySelection: Option[SystemClipboard[IO]] =
    Option.when(SdlClipboard.hasPrimarySelection(videoDriver))(SdlClipboard.primary(window))

  override def urlOpener: Option[ExternalBrowser.Opener] = Some(ExternalBrowser.desktop)

  def eventThread(task: Runnable): Unit = window.post(_ => task.run())

  def shutdownState(moment: String): List[String] = List(s"[SHUTDOWN] sdl $moment: ${window.threadState}")

  private def pressed(key: String): IO[Unit] =
    val code = SdlLayouts.keycode(key)
    window.pushKey(down = true, code, 0) *> window.pushKey(down = false, code, 0)

object SdlWindowHost:

  def apply(window: SdlGlWindow, control: SdlWindowControl): IO[SdlWindowHost] =
    for
      handler     <- Deferred[IO, SdlInputHandler]
      videoDriver <- window.onSdlThread(_.currentVideoDriver)
    yield new SdlWindowHost(window, control, handler, videoDriver)
