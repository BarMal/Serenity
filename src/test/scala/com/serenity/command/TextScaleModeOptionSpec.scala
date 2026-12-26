package com.serenity.command

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Text scale "off" drew as automatic text does, so the settings offer only Auto and Manual (#2389). */
class TextScaleModeOptionSpec extends AnyFlatSpec with Matchers:

  "The text scale setting" should "offer Auto and Manual, and no Off" in {
    CommandRunnerSettingsItems.textScaleModeOptionItem(Map.empty).options.map(_.label) shouldBe List("Auto", "Manual")
  }
