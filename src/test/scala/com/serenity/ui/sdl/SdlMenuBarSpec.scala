package com.serenity.ui.sdl

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.frontend.FrontendRuntime
import com.serenity.keystroke.events.{Event, MenuBarDrawnInApp, TitleBarDrawnInApp, WindowMaximized}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An SDL window has no menu bar of its own, so the application draws one in it, except on macOS, whose menu bar at the
  * top of the screen stays the system's. A window without a border has its title bar drawn by the application too.
  */
class SdlMenuBarSpec extends AnyFlatSpec with Matchers:

  final private class Window(initiallyMaximized: Boolean):
    val maximized = new AtomicBoolean(initiallyMaximized)
    val onChange  = new AtomicReference[Option[() => Unit]](None)
    val titleBar  = SdlMenuBar.DrawnTitleBar(() => maximized.get, told => onChange.set(Some(told)))

    def change(to: Boolean): Unit =
      maximized.set(to)
      onChange.get.foreach(_())

  private def sent(
    osName: String,
    titleBar: Option[SdlMenuBar.DrawnTitleBar] = None,
    after: () => Unit = () => ()
  ): Option[List[Event]] =
    SdlMenuBar.forOs(osName, titleBar).map { open =>
      (for
        events <- Ref.of[IO, List[Event]](Nil)
        host = FrontendRuntime.MenuHost(
          IO.raiseError(new IllegalStateException("not read")),
          _.unsafeRunSync(),
          event => events.update(_ :+ event)
        )
        _   <- open(host).use_
        _   <- IO(after())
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

  "An SDL window without a border" should "tell the application it draws the title bar, and whether it is maximized" in {
    sent("Linux", Some(Window(initiallyMaximized = true).titleBar)) shouldBe
      Some(List(MenuBarDrawnInApp, TitleBarDrawnInApp, WindowMaximized(true)))
  }

  it should "tell the application each time it is maximized or restored, as it is when told" in {
    val window = Window(initiallyMaximized = false)
    sent(
      "Linux",
      Some(window.titleBar),
      () =>
        window.change(true); window.change(false)
    ) shouldBe
      Some(
        List(
          MenuBarDrawnInApp,
          TitleBarDrawnInApp,
          WindowMaximized(false),
          WindowMaximized(true),
          WindowMaximized(false)
        )
      )
  }
