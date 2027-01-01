package com.serenity.ui.sdl

import java.io.IOException
import java.net.URI

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.diagnostics.Platform
import com.serenity.process.{FakeLauncher, FakeProcess, ProcessService}
import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlUrlOpenerSpec extends AnyFlatSpec with Matchers:

  private val page = URI.create("https://github.com/BarMal/Serenity/releases?tab=all&q=1")

  private def opening(launcher: FakeLauncher): IO[Either[Throwable, Unit]] =
    for
      logger  <- RecordingLogger.create
      service <- ProcessService.create(launcher)(using logger)
      result  <- SdlUrlOpener.opener(service, Platform.Other)(using logger)(page).attempt
    yield result

  "The SDL host's URL opener" should "hand the opener the URL exactly, query and all" in {
    val launcher = FakeLauncher(List(FakeProcess(pid = 3)))
    opening(launcher).unsafeRunSync() shouldBe Right(())
    launcher.specs.unsafeRunSync().map(_.command) shouldBe Vector(List("xdg-open", page.toString))
  }

  it should "fail when the opener cannot be started, so the caller's notice still carries the URL" in {
    val launcher = FakeLauncher(Nil, failToStart = Some(new IOException("no xdg-open")))
    opening(launcher).unsafeRunSync().left.map(_.getMessage) shouldBe Left("no xdg-open")
  }
