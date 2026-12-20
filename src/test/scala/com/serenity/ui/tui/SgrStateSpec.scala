package com.serenity.ui.tui

import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SgrStateSpec extends AnyFlatSpec with Matchers:

  private val fg     = RenderColor.fromRgba(200, 200, 200)
  private val bg     = RenderColor.fromRgba(10, 10, 10)
  private val plain  = SgrState.of(fg, bg, TextStyle.normal)
  private val struck = SgrState.of(fg, bg, TextStyle.normal.copy(isStrikethrough = true))

  "An SGR transition" should "switch strikethrough on with 9 and off with 29" in {
    SgrState.transition(Some(plain), struck) shouldBe "\u001b[9m"
    SgrState.transition(Some(struck), plain) shouldBe "\u001b[29m"
  }

  it should "set strikethrough again after a reset" in {
    SgrState.transition(None, struck).split("[\\[;m]").toList should contain("9")
  }
