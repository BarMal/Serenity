package com.serenity.ui.animation

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PanelMoveSpec extends AnyFlatSpec with Matchers:

  "A panel" should "take 200 ms to appear and 190 ms to leave, as docs/design-language.md says" in {
    PanelMove.appearing(zoom = false).duration shouldBe 200.millis
    PanelMove.leaving(zoom = false).duration shouldBe 190.millis
  }

  it should "fade where it stands when motion is reduced, for all of the time it has" in {
    for move <- List(PanelMove.appearing(zoom = true, reduced = true), PanelMove.leaving(zoom = true, reduced = true))
    do
      move.to.copy(opacity = 1f) shouldBe AnimationPose.Rest
      move.from.copy(opacity = 1f) shouldBe AnimationPose.Rest
      Set(move.to.opacity, move.from.opacity) shouldBe Set(0f, 1f)
      move.fadeShare shouldBe 1f
  }

  it should "be wholly visible a third of the way into appearing" in {
    val move  = PanelMove.appearing(zoom = false)
    val shown = Transition(move.from, move.to, move.duration, fadeShare = move.fadeShare)

    shown.poseAt(67.millis).opacity shouldBe 1f +- 0.001f
    shown.poseAt(67.millis).offsetY should be > 0f
  }
