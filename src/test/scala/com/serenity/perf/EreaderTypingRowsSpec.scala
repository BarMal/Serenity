package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.StateManagerOwner
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The e-reader typing rows time the drawing of what was typed, whatever text font the configuration names: laid out in
  * one font and drawn in another, the paragraph typed into was off screen, and the row timed a frame with no text on
  * it.
  */
class EreaderTypingRowsSpec extends AnyFlatSpec with Matchers:

  for family <- List("SansSerif", "Serif", "Noto Sans") do
    s"An e-reader typing row set in $family" should "draw the text typed" in
      StateManagerOwner.scoped {
        val fonts  = EreaderTypingBenchmarks.config.editorConfig.fontConfig
        val config = EreaderTypingBenchmarks.config.withFontConfig(fonts.copy(textFontFamily = family))
        val row =
          EreaderTypingBenchmarks.typingBenchmark("spec", LaptopFrameBenchmarks.proseStateManager(config = config)._1)
        noException should be thrownBy row.verify()
      }
