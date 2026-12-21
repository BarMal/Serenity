package com.serenity.config

import java.nio.file.Files

import com.serenity.TestTemp
import com.serenity.config.AppConfigOps.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `notices.placement` puts the notice strip along the top or the bottom edge of the window (#2570 item 9). */
class NoticePlacementConfigSpec extends AnyFlatSpec with Matchers:

  private val settingKey = "notices.placement"

  private def loaded(content: String): ConfigLoadResult =
    val file = TestTemp.file("serenity-notice-placement", ".conf")
    Files.writeString(file, content)
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString))

  private def placement(content: String): NoticePlacement =
    loaded(content).config.surfaceConfig.noticePlacement

  "The notice placement setting" should "default to the bottom edge" in {
    AppConfig.default.surfaceConfig.noticePlacement shouldBe NoticePlacement.Bottom
    ConfigRegistry.defaultFor(settingKey).map(_.rendered) shouldBe Some("bottom")
  }

  it should "be written to the reference config" in {
    ConfigRegistry.writtenKeys should contain(settingKey)
  }

  it should "read each of its two values, ignoring case and surrounding space" in {
    placement(s"$settingKey = top\n") shouldBe NoticePlacement.Top
    placement(s"$settingKey =  Bottom \n") shouldBe NoticePlacement.Bottom
  }

  it should "report an unknown value with the accepted choices and keep the default" in {
    val result = loaded(s"$settingKey = corner\n")
    val entry  = result.report.invalidEntries.find(_.key == settingKey)
    entry.map(_.value) shouldBe Some("corner")
    entry.map(_.reason).getOrElse("") should include("top or bottom")
    result.config.surfaceConfig.noticePlacement shouldBe NoticePlacement.Bottom
  }

  it should "round-trip through the config file format" in {
    val rendered = ConfigFileFormat.render(AppConfig.default.withNoticePlacement(NoticePlacement.Top), "linux")
    rendered.should(include("notices.placement = top"))
  }

  "NoticePlacement.fromConfigKey" should "name each choice by its configKey" in {
    NoticePlacement.values.toList.map(choice => NoticePlacement.fromConfigKey(choice.configKey)) shouldBe
      NoticePlacement.values.toList.map(Some(_))
  }
