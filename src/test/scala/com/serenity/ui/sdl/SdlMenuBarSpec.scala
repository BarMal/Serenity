package com.serenity.ui.sdl

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.frontend.FrontendRuntime
import com.serenity.keystroke.events.{Event, MenuBarDrawnInApp}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An SDL window has no menu bar of its own, so the application draws one in it, except on macOS, whose menu bar at the
  * top of the screen stays the system's.
  */
class SdlMenuBarSpec extends AnyFlatSpec with Matchers:

  private def sent(osName: String): Option[List[Event]] =
    SdlMenuBar.forOs(osName).map { open =>
      (for
        events <- Ref.of[IO, List[Event]](Nil)
        host = FrontendRuntime.MenuHost(
          IO.raiseError(new IllegalStateException("not read")),
          _ => (),
          event => events.update(_ :+ event)
        )
        _   <- open(host).use_
        all <- events.get
      yield all).unsafeRunSync()
    }

  "An SDL window on Linux or Windows" should "tell the application it draws the menu bar itself" in {
    sent("Linux") shouldBe Some(List(MenuBarDrawnInApp))
    sent("Windows 11") shouldBe Some(List(MenuBarDrawnInApp))
  }

  "An SDL window on macOS" should "leave the menu bar to the system" in {
    sent("Mac OS X") shouldBe None
  }
