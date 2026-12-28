package com.serenity.ui.presets

import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.AppState
import io.circe.parser.decode
import io.circe.syntax.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1999: a preset can ask for full screen. One saved while the window is in full screen asks for it; any other leaves
  * the window as it is, and so does every preset written before the field existed.
  */
class UiPresetFullScreenSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  "A captured preset" should "ask for full screen only when the window was in full screen" in {
    UiPreset.capture("Desk", AppState.initial, None, fullScreen = true).fullScreen shouldBe Some(true)
    UiPreset.capture("Desk", AppState.initial, None, fullScreen = false).fullScreen shouldBe None
  }

  "A stored preset" should "keep its full-screen choice through the store's codec" in
    List(Some(true), Some(false), None).foreach { choice =>
      val preset = UiPreset(name = "Desk", config = AppConfig.default, fullScreen = choice)
      decode[UiPreset](preset.asJson.noSpaces).map(_.fullScreen) shouldBe Right(choice)
    }

  it should "write nothing about full screen when it leaves the window alone" in {
    UiPreset(name = "Desk", config = AppConfig.default).asJson.hcursor.downField("fullScreen").focus shouldBe None
  }

  it should "leave the window alone when written before presets could ask for full screen" in {
    val older = UiPreset(name = "Desk", config = AppConfig.default).asJson.mapObject(_.remove("fullScreen"))
    decode[UiPreset](older.noSpaces).map(preset => (preset.fullScreen, preset.unknownFields.isEmpty)) shouldBe
      Right((None, true))
  }

  "The built-in Writing preset" should "leave the window alone until a writer opts in" in {
    UiPreset.builtIn("Writing").flatMap(_.fullScreen) shouldBe None
  }
