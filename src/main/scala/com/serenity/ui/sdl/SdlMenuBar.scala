package com.serenity.ui.sdl

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.serenity.frontend.FrontendRuntime
import com.serenity.keystroke.events.{MenuBarDrawnInApp, TitleBarDrawnInApp, WindowMaximized}

/** An SDL window has no menu bar of its own, so the application draws one in it as `ui.menu_bar` says (#2380). macOS
  * keeps the menu bar at the top of the screen, which is the system's, so none is drawn there. A window without a
  * border has no title bar either, so the application draws that too.
  */
private[sdl] object SdlMenuBar:

  /** A window whose title bar the application draws: whether it is maximized now, and a way to hear that it changed. */
  final case class DrawnTitleBar(isMaximized: () => Boolean, onMaximizedChange: (() => Unit) => Unit)

  def forOs(
    osName: String,
    titleBar: Option[DrawnTitleBar] = None
  ): Option[FrontendRuntime.MenuHost => Resource[IO, Unit]] =
    Option.unless(osName.toLowerCase(java.util.Locale.ROOT).contains("mac"))(host =>
      Resource.eval(host.applyEvent(MenuBarDrawnInApp) *> titleBar.traverse_(drawn(host, _)))
    )

  // Read when applied, not when told: a change that arrives late still leaves the application with how the window is.
  private def drawn(host: FrontendRuntime.MenuHost, titleBar: DrawnTitleBar): IO[Unit] =
    val maximized = IO(titleBar.isMaximized()).flatMap(now => host.applyEvent(WindowMaximized(now)))
    host.applyEvent(TitleBarDrawnInApp) *>
      IO(titleBar.onMaximizedChange(() => host.runAsync(maximized))) *>
      maximized
