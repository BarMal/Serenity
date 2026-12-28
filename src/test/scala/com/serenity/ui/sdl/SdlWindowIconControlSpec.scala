package com.serenity.ui.sdl

import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlWindowIconControlSpec extends AnyFlatSpec with Matchers:
  import SdlWindowControlFixture.*

  "An SDL window's icon" should "be asked of SDL" in {
    val window = harness
    val icon   = SdlIcon(1, 1, IArray[Byte](1, 2, 3, 4))
    window.control.setIcon(icon)
    window.commands.asked shouldBe Vector(Asked.Icon(icon))
  }

  private def firstPaintLine(window: Harness): String =
    settled(RecordingLogger.create.flatMap(logger => window.control.reportFirstPaints(logger) *> logger.messages)) match
      case Vector(line) => line
      case other        => fail(s"expected one line, got $other")

  it should "say in its first-paint line that its icon is shown" in {
    val window = harness
    window.commands.iconAnswer.set(Some(Right(())))
    window.control.setIcon(SdlIcon(1, 1, IArray[Byte](1, 2, 3, 4)))
    firstPaintLine(window) should endWith(" icon=shown")
  }

  it should "say there why a compositor refused its icon, which is no failure of the window" in {
    val window  = harness
    val refusal = SdlError.Call("SDL_SetWindowIcon", "wayland: cannot set icon")
    window.commands.iconAnswer.set(Some(Left(refusal)))
    window.control.setIcon(SdlIcon(1, 1, IArray[Byte](1, 2, 3, 4)))
    firstPaintLine(window) should endWith(" icon=refused (SDL_SetWindowIcon failed: wayland: cannot set icon)")
  }

  it should "leave its icon out of the first-paint line until SDL has answered" in {
    val window = harness
    window.control.setIcon(SdlIcon(1, 1, IArray[Byte](1, 2, 3, 4)))
    firstPaintLine(window) should not include "icon="
  }
