package com.serenity.io

import java.io.IOException
import java.net.URI
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.diagnostics.Platform
import com.serenity.process.{FakeLauncher, FakeProcess, ProcessService}
import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every window, Swing's and SDL's, opens a URL the OS's own way: `java.awt.Desktop` would start AWT. */
class ExternalBrowserDesktopSpec extends AnyFlatSpec with Matchers:

  private val page = URI.create("https://github.com/BarMal/Serenity/releases?tab=all&q=1")

  private def opening(launcher: FakeLauncher, platform: Platform = Platform.Other): IO[Either[Throwable, Unit]] =
    for
      logger  <- RecordingLogger.create
      service <- ProcessService.create(launcher)(using logger)
      // The fake opener never exits; the hand-off must not wait for it.
      result <- ExternalBrowser.desktopOpener(service, platform)(using logger)(page).timeout(2.seconds).attempt
    yield result

  "The desktop URL opener" should "hand the opener the URL exactly, query and all" in {
    val launcher = FakeLauncher(List(FakeProcess(pid = 3)))
    opening(launcher).unsafeRunSync() shouldBe Right(())
    launcher.specs.unsafeRunSync().map(_.command) shouldBe Vector(List("xdg-open", page.toString))
  }

  it should "fail when the opener cannot be started, so the caller's notice still carries the URL" in {
    val launcher = FakeLauncher(Nil, failToStart = Some(new IOException("no xdg-open")))
    opening(launcher).unsafeRunSync().left.map(_.getMessage) shouldBe Left("no xdg-open")
  }

  // SDL_OpenURL must run on SDL's main thread, the one that delivers input, and on Linux it waits there for a Wayland
  // activation token and the D-Bus portal before it starts xdg-open: either stalls the window. Do not route back to it.
  it should "start the OS's own opener, detached, rather than call SDL_OpenURL" in {
    def startedOn(platform: Platform): Vector[List[String]] =
      val launcher = FakeLauncher(List(FakeProcess(pid = 5)))
      opening(launcher, platform).unsafeRunSync()
      launcher.specs.unsafeRunSync().map(_.command)
    startedOn(Platform.Other) shouldBe Vector(List("xdg-open", page.toString))
    startedOn(Platform.MacOs) shouldBe Vector(List("open", page.toString))
  }

  it should "never reach AWT, which a terminal or SDL launch must not start" in {
    Files.readString(Path.of("src/main/scala/com/serenity/io/ExternalBrowser.scala")) should not include "java.awt"
  }
