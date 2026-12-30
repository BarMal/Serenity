package com.serenity.input

import com.serenity.input.AltTap.Input
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AltTapSpec extends AnyFlatSpec with Matchers:

  private def taps(inputs: Input*): Int =
    inputs
      .foldLeft((AltTap.State.Idle, 0)):
        case ((state, count), input) =>
          val (next, tapped) = AltTap.step(state, input)
          (next, if tapped then count + 1 else count)
      ._2

  "Alt pressed and released alone" should "be a tap" in {
    taps(Input.AltDown(alone = true), Input.AltUp) shouldBe 1
  }

  it should "stay one tap while the held key auto-repeats its press" in {
    taps(Input.AltDown(alone = true), Input.AltDown(alone = true), Input.AltDown(alone = true), Input.AltUp) shouldBe 1
  }

  it should "be a tap each time it is repeated" in {
    val once = Seq(Input.AltDown(alone = true), Input.AltUp)
    taps((once ++ once)*) shouldBe 2
  }

  "Alt used as a modifier" should "not be a tap when another key goes down while it is held" in {
    taps(Input.AltDown(alone = true), Input.OtherDown, Input.AltUp) shouldBe 0
  }

  it should "not be a tap when Alt came down with another modifier already held" in {
    taps(Input.AltDown(alone = false), Input.AltUp) shouldBe 0
  }

  it should "not leave a tap armed for the next lone release" in {
    taps(Input.AltDown(alone = true), Input.OtherDown, Input.AltUp, Input.AltUp) shouldBe 0
  }

  "A release of Alt with no press seen" should "not be a tap" in {
    taps(Input.AltUp) shouldBe 0
  }
