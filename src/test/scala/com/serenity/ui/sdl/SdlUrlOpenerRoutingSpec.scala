package com.serenity.ui.sdl

import java.net.URI

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.diagnostics.Platform
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlUrlOpenerRoutingSpec extends AnyFlatSpec with Matchers:

  private val page = URI.create("https://github.com/BarMal/Serenity/releases")

  private def routedOn(platform: Platform): List[String] =
    val used = Ref.unsafe[IO, List[String]](Nil)
    SdlUrlOpener
      .forPlatform(platform, detached = _ => used.update(_ :+ "detached"), sdl = _ => used.update(_ :+ "sdl"))(page)
      .unsafeRunSync()
    used.get.unsafeRunSync()

  // SDL_OpenURL on Linux asks the compositor for an activation token and then the D-Bus portal, on the thread that
  // delivers input, before it starts xdg-open: either can stall the window. Do not route Linux back to it.
  "The SDL host's URL opener" should "start xdg-open detached on Linux rather than call SDL_OpenURL" in {
    routedOn(Platform.Other) shouldBe List("detached")
  }

  it should "leave Windows and macOS to SDL" in {
    routedOn(Platform.Windows) shouldBe List("sdl")
    routedOn(Platform.MacOs) shouldBe List("sdl")
  }
