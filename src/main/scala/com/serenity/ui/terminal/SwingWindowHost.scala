package com.serenity.ui.terminal

import javax.swing.SwingUtilities

import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import com.serenity.app.TrialHost
import com.serenity.command.CommandId
import com.serenity.command.menu.MenuDispatch
import com.serenity.config.{MenuBarMode, PreferredWindowSize, WindowChromeMode}
import com.serenity.diagnostics.FrameTimings
import com.serenity.frontend.{FramePresenting, FrontendRuntime}
import com.serenity.input.{InputHandler, InputRouter}
import com.serenity.io.{FileDialog, FileDialogSelection, SwingFileDialog}
import com.serenity.keystroke.events.Event
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}
import com.serenity.ui.host.{InputSettings, WindowControl, WindowHost, WindowPlacement, WindowPlacementStore}
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.{PresentationSite, RenderTarget}

/** The Swing window as a [[WindowHost]]: the window is both the render target and the control, and the AWT listeners,
  * menu bar and dialogs hang off its canvas. The menu bar needs the input handler the runtime builds later, so the
  * handler is passed to it through `menuInput`.
  */
final class SwingWindowHost private (val window: SwingWindow, menuInput: Deferred[IO, SwingInputHandler[IO, Event]])
    extends WindowHost:

  def target: RenderTarget   = window
  def control: WindowControl = window

  def inputHandler(router: InputRouter[IO, Event], settings: InputSettings): IO[InputHandler[IO]] =
    IO.pure(
      new SwingInputHandler[IO, Event](
        window.canvas,
        router,
        settings.metrics,
        settings.uiMetrics,
        settings.wheelScrollLines,
        settings.frameTimings,
        settings.imeDiagnostics
      )
    ).flatTap(menuInput.complete(_).void)
      .widen

  override def typeCharacter(char: Char): IO[Unit] =
    menuInput.get.flatMap(handler => IO(handler.submitTypedChar(char)))

  override def pressPageDown: IO[Unit] =
    menuInput.get.flatMap(handler => IO(handler.submitKey(KeyStrokeInfo(InputKey.PageDown, None, Set.empty))))

  override def pressEscape: IO[Unit] =
    menuInput.get.flatMap(handler => IO(handler.submitKey(KeyStrokeInfo(InputKey.Escape, None, Set.empty))))

  override def toggleTheme: IO[Unit] =
    menuInput.get.flatMap(handler => IO(handler.submit(MenuDispatch.eventFor(CommandId("toggle-theme")))))

  override def trial: Option[TrialHost] = Some(SwingTrialHost(this))

  def menus(mode: MenuBarMode): Option[FrontendRuntime.MenuHost => Resource[IO, Unit]] =
    Option.when(SwingMenuBar.enabledFor(System.getProperty("os.name", ""), mode))(
      SwingMenuBar.resource(window, menuInput.get, mode)
    )

  def fileDialog(selection: FileDialogSelection.Decision): FileDialog =
    SwingFileDialog(window.canvas, selection)

  override def framePresenting: Option[FramePresenting] = Some(new FramePresenting:
    def published: Int                        = window.publishedFrames
    def onPresented(shown: Int => Unit): Unit = window.presented.setRuntime(shown))

  def eventThread(task: Runnable): Unit = SwingUtilities.invokeLater(task)

  def shutdownState(moment: String): List[String] = AwtStateProbe.describe(moment, AwtStateProbe.current())

object SwingWindowHost:

  /** `named` is as in [[WindowClass.takeFrom]]. */
  def resource(
    metrics: CellMetrics,
    chromeMetrics: CellMetrics,
    chromeMode: WindowChromeMode,
    preferredWindowSize: Option[PreferredWindowSize],
    frameTimings: FrameTimings,
    title: String,
    prepareSurface: PresentationSite => Unit = _ => (),
    named: Runnable => Thread = new Thread(_),
    placements: Option[WindowPlacementStore] = None
  ): Resource[IO, WindowHost] =
    Resource
      .eval(WindowClass.takeFrom(named) >> IO.blocking(savedPlacement(placements)))
      .flatMap(placement =>
        SwingWindow.resource(metrics, chromeMetrics, chromeMode, preferredWindowSize, frameTimings, title, placement)
      )
      // Released before the window is, while it can still say where it is.
      .flatTap(window => placements.fold(Resource.unit[IO])(store => Resource.onFinalize(savePlacement(store, window))))
      // As soon as the window is shown, beside the rest of start-up: the first frame finds the surface made.
      .evalTap(window => IO.blocking(prepareSurface(window.presentationSite)).attempt.start)
      .evalMap(window =>
        Deferred[IO, SwingInputHandler[IO, Event]].map(menuInput => new SwingWindowHost(window, menuInput))
      )

  /** The saved placement, moved onto a screen if the one it was on has gone; none when there is none to read. */
  private def savedPlacement(placements: Option[WindowPlacementStore]): Option[WindowPlacement] =
    placements.flatMap(_.readBlocking()).flatMap(WindowPlacement.onScreens(_, SwingWindowPlacing.screenAreas()))

  // A window that cannot be placed next time is no reason for a quit to fail.
  private def savePlacement(store: WindowPlacementStore, window: WindowControl): IO[Unit] =
    window.currentPlacement.fold(IO.unit)(store.write).handleError(_ => ())
