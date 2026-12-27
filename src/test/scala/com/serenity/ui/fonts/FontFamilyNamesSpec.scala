package com.serenity.ui.fonts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The families fontconfig reports are the one input to the terminal's font lists that we do not control. */
class FontFamilyNamesSpec extends AnyFlatSpec with Matchers:

  "Fontconfig.parseListed" should "read each family's name and pitch, sorted, a family once" in {
    Fontconfig.parseListed("Inter\t\nHack\t100\nInter\t\n\nTerminus\t110\nNoto Sans Mono CJK JP\t90\n") shouldBe List(
      Fontconfig.Listed("Hack", fixedPitch = true),
      Fontconfig.Listed("Inter", fixedPitch = false),
      Fontconfig.Listed("Noto Sans Mono CJK JP", fixedPitch = false),
      Fontconfig.Listed("Terminus", fixedPitch = true)
    )
  }

  it should "call a family fixed-pitch when any of its fonts is, whichever is listed first" in {
    Fontconfig.parseListed("Hack\t\nHack\t100\n") shouldBe List(Fontconfig.Listed("Hack", fixedPitch = true))
  }

  it should "give nothing for empty output" in {
    Fontconfig.parseListed(" \n\t\n") shouldBe Nil
  }
