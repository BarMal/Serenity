package com.serenity.ui.terminal

import com.serenity.state.models.FullScreenRequest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Swing window's full-screen bookkeeping: AWT keeps the windowed bounds itself, so what the window has to remember
  * is whether it was maximized, to maximize it again on the way out.
  */
class SwingFullScreenPlanSpec extends AnyFlatSpec with Matchers:

  import SwingFullScreen.{Placement, Step}

  "Swing full screen" should "enter from a window, remembering whether it was maximized" in {
    SwingFullScreen.plan(FullScreenRequest.Toggle, Placement.Windowed, maximizedNow = false) shouldBe
      Some(Step.Enter(Placement.FullScreen(wasMaximized = false)))
    SwingFullScreen.plan(FullScreenRequest.Enter, Placement.Windowed, maximizedNow = true) shouldBe
      Some(Step.Enter(Placement.FullScreen(wasMaximized = true)))
  }

  it should "leave back to the window it came from, maximized again only if it was" in {
    SwingFullScreen.plan(
      FullScreenRequest.Toggle,
      Placement.FullScreen(wasMaximized = true),
      maximizedNow = false
    ) shouldBe
      Some(Step.Leave(remaximize = true))
    SwingFullScreen.plan(
      FullScreenRequest.Leave,
      Placement.FullScreen(wasMaximized = false),
      maximizedNow = true
    ) shouldBe
      Some(Step.Leave(remaximize = false))
  }

  it should "do nothing when the window is already where the request wants it" in {
    SwingFullScreen.plan(
      FullScreenRequest.Enter,
      Placement.FullScreen(wasMaximized = false),
      maximizedNow = false
    ) shouldBe
      None
    SwingFullScreen.plan(FullScreenRequest.Leave, Placement.Windowed, maximizedNow = true) shouldBe None
  }
