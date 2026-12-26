package com.serenity.config

import java.nio.file.Files

import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `editor.clipboard.primary_selection` turns the Linux primary selection on and off (#3143): selecting copies, a
  * middle click pastes.
  */
class PrimarySelectionConfigSpec extends AnyFlatSpec with Matchers:

  private val settingKey = "editor.clipboard.primary_selection"

  private def loaded(content: String): ConfigLoadResult =
    val file = TestTemp.file("serenity-primary-selection", ".conf")
    Files.writeString(file, content)
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString))

  "The primary selection setting" should "default to on" in {
    AppConfig.default.inputConfig.primarySelection shouldBe true
    ConfigRegistry.defaultFor(settingKey).map(_.rendered) shouldBe Some("true")
  }

  it should "be written to the reference config" in {
    ConfigRegistry.writtenKeys should contain(settingKey)
  }

  it should "read off and on" in {
    loaded(s"$settingKey = false\n").config.inputConfig.primarySelection shouldBe false
    loaded(s"$settingKey = true\n").config.inputConfig.primarySelection shouldBe true
  }

  it should "report a value that is not a boolean and keep the default" in {
    val result = loaded(s"$settingKey = sometimes\n")
    result.report.invalidEntries.map(_.key) should contain(settingKey)
    result.config.inputConfig.primarySelection shouldBe true
  }
