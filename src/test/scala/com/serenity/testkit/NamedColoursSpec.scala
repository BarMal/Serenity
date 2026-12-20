package com.serenity.testkit

import java.awt.Color

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NamedColoursSpec extends AnyFlatSpec with Matchers:

  "NamedColours" should "hold exactly the ARGB values of the java.awt.Color constants of the same names" in
    List(
      NamedColours.Red     -> Color.RED,
      NamedColours.Green   -> Color.GREEN,
      NamedColours.Blue    -> Color.BLUE,
      NamedColours.Yellow  -> Color.YELLOW,
      NamedColours.Magenta -> Color.MAGENTA,
      NamedColours.Gray    -> Color.GRAY
    ).foreach((named, awt) => named.argb shouldBe awt.getRGB)
