package com.serenity.io

import java.io.IOException
import java.net.URI
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.diagnostics.Platform
import com.serenity.process.{FakeLauncher, FakeProcess, OutputHandling, ProcessLauncher, ProcessService}
import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ExternalBrowserSpec extends AnyFlatSpec with Matchers:

  private val page = URI.create("https://example.org/releases?tab=latest&sort=new")

  "ExternalBrowser.command" should "use each OS's own opener, the URL passed as one argument" in {
    ExternalBrowser.command(Platform.Other, page) shouldBe Some(List("xdg-open", page.toString))
    ExternalBrowser.command(Platform.MacOs, page) shouldBe Some(List("open", page.toString))
  }

  it should "leave Windows to ShellExecuteW, since `cmd /c start` mangles an `&` in a URL" in {
    ExternalBrowser.command(Platform.Windows, page) shouldBe None
  }

  "ExternalBrowser.open" should "fail when the opener cannot be started, so the caller can show the URL instead" in {
    val failure = (for
      logger <- RecordingLogger.create
      service <- ProcessService
        .create(FakeLauncher(Nil, failToStart = Some(new IOException("no xdg-open"))))(using logger)
      result <- ExternalBrowser.open(service, Platform.Other)(page).attempt
    yield result).unsafeRunSync()

    failure.left.map(_.getMessage) shouldBe Left("no xdg-open")
  }

  it should "return at once, with the opener's output discarded, even when the opener never exits" in {
    // xdg-open with no desktop runs the browser itself until the browser closes; nothing may wait for that.
    val launcher = FakeLauncher(List(FakeProcess(pid = 7)))
    val specs = (for
      logger  <- RecordingLogger.create
      service <- ProcessService.create(launcher)(using logger)
      _       <- ExternalBrowser.open(service, Platform.Other)(page).timeout(2.seconds)
      started <- launcher.specs
    yield started).unsafeRunSync()

    specs.map(spec => (spec.command, spec.output)) shouldBe
      Vector((List("xdg-open", page.toString), OutputHandling.Discard))
  }

  it should "hand the URL, whole, to the browser xdg-open picks" in {
    val linux = !System.getProperty("os.name", "").toLowerCase.matches(".*(windows|mac).*")
    assume(linux && ExternalBrowserSpec.onPath("xdg-open"), "needs xdg-open")
    val dir      = TestTemp.directory("browser-spec")
    val received = dir.resolve("opened.txt")
    val browser  = dir.resolve("browser.sh")
    Files.writeString(browser, s"#!/bin/sh\nprintf %s \"$$1\" > '$received'\n")
    browser.toFile.setExecutable(true)

    (for
      logger  <- RecordingLogger.create
      service <- ProcessService.create(ProcessLauncher.system)(using logger)
      _       <- ExternalBrowser.open(service, Platform.Other, ExternalBrowserSpec.onlyBrowser(browser, dir))(page)
      opened  <- ExternalBrowserSpec.waitFor(received, 10.seconds)
    yield opened).unsafeRunSync() shouldBe Some(page.toString)
  }

object ExternalBrowserSpec:

  /** `$BROWSER` alone: xdg-open prefers a desktop's registered `https` handler, as a CI runner with a browser installed
    * has, so the spec gives it empty XDG folders and no desktop to find one in.
    */
  def onlyBrowser(browser: Path, emptyFolder: Path): Map[String, String] =
    Map(
      "BROWSER"             -> browser.toString,
      "XDG_CURRENT_DESKTOP" -> "",
      "XDG_DATA_HOME"       -> emptyFolder.toString,
      "XDG_DATA_DIRS"       -> emptyFolder.toString,
      "XDG_CONFIG_HOME"     -> emptyFolder.toString,
      "XDG_CONFIG_DIRS"     -> emptyFolder.toString
    )

  def onPath(command: String): Boolean =
    sys.env
      .getOrElse("PATH", "")
      .split(java.io.File.pathSeparator)
      .exists(dir => Files.isExecutable(Path.of(dir, command)))

  def waitFor(file: Path, within: FiniteDuration): IO[Option[String]] =
    IO.blocking(Option.when(Files.exists(file))(Files.readString(file)).filter(_.nonEmpty)).flatMap {
      case found @ Some(_)                 => IO.pure(found)
      case None if within <= Duration.Zero => IO.none
      case None                            => IO.sleep(100.millis) >> waitFor(file, within - 100.millis)
    }
