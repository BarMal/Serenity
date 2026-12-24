package com.serenity.app

import java.nio.file.Paths

import scala.concurrent.duration.DurationInt

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MacDesktopIntegrationSpec extends AnyFlatSpec with Matchers:

  "The desktop a windowed launch listens to" should "be AWT's on macOS, the only desktop with open-file and quit events" in {
    MacDesktopIntegration.forOs("Mac OS X") shouldBe a[MacDesktopIntegration]
  }

  it should "not touch AWT's Desktop on Linux or Windows, whose peers raise neither event" in {
    // Asking AWT whether it has a desktop at all starts GTK on Linux, which costs a cold start for nothing.
    MacDesktopIntegration.forOs("Linux") shouldBe DesktopEvents.none
    MacDesktopIntegration.forOs("Windows 11") shouldBe DesktopEvents.none
  }

  "A desktop with no events" should "attach and raise nothing" in {
    val raised = DesktopHooks.install(DesktopEvents.none, gui = true).use { hooks =>
      hooks.openedFiles
        .merge(hooks.quitRequests.as(List(Paths.get("quit"))))
        .interruptAfter(100.millis)
        .compile
        .toList
    }
    raised.unsafeRunSync() shouldBe empty
  }
