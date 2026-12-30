package com.serenity.ui.sdl

import cats.effect.{IO, Resource}
import com.serenity.frontend.FrontendRuntime
import com.serenity.keystroke.events.MenuBarDrawnInApp

/** An SDL window has no menu bar of its own, so the application draws one in it as `ui.menu_bar` says (#2380). macOS
  * keeps the menu bar at the top of the screen, which is the system's, so none is drawn there.
  */
private[sdl] object SdlMenuBar:

  def forOs(osName: String): Option[FrontendRuntime.MenuHost => Resource[IO, Unit]] =
    Option.unless(osName.toLowerCase(java.util.Locale.ROOT).contains("mac"))(host =>
      Resource.eval(host.applyEvent(MenuBarDrawnInApp))
    )
