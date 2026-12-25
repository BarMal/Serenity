package com.serenity.ui.sdl

import java.net.URI

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import com.serenity.diagnostics.Platform
import com.serenity.process.{FakeLauncher, FakeProcess, ProcessService}
import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlUrlOpenerRoutingSpec extends AnyFlatSpec with Matchers:

  private val page = URI.create("https://github.com/BarMal/Serenity/releases")

  private def startedOn(platform: Platform): Vector[List[String]] =
    val launcher = FakeLauncher(List(FakeProcess(pid = 5)))
    (for
      logger  <- RecordingLogger.create
      service <- ProcessService.create(launcher)(using logger)
      // The fake opener never exits; the hand-off must not wait for it.
      _       <- SdlUrlOpener.opener(service, platform)(using logger)(page).timeout(2.seconds)
      started <- launcher.specs
    yield started.map(_.command)).unsafeRunSync()

  // SDL_OpenURL must run on SDL's main thread, the one that delivers input, and on Linux it waits there for a Wayland
  // activation token and the D-Bus portal before it starts xdg-open: either stalls the window. Do not route back to it.
  "The SDL host's URL opener" should "start the OS's own opener, detached, rather than call SDL_OpenURL" in {
    startedOn(Platform.Other) shouldBe Vector(List("xdg-open", page.toString))
    startedOn(Platform.MacOs) shouldBe Vector(List("open", page.toString))
  }
