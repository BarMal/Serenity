package com.serenity.app

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StartupFailureDialogSpec extends AnyFlatSpec with Matchers:

  "The dialog for a failed launch" should "be the window host's own, so an SDL launch never starts AWT to say it failed" in {
    StartupFailureDialog.forLaunch(windowed = true, WindowHostChoice.Swing) shouldBe StartupFailureDialog.Swing
    StartupFailureDialog.forLaunch(windowed = true, WindowHostChoice.Sdl3) shouldBe StartupFailureDialog.Sdl
  }

  it should "be none for a terminal launch, whose console message is all there is" in
    WindowHostChoice.values.foreach(host =>
      StartupFailureDialog.forLaunch(windowed = false, host) shouldBe StartupFailureDialog.ConsoleOnly
    )
