package com.serenity.config

import java.nio.file.Files

import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `notices.tint` and `notices.accent_bar` style the notice strip by level (#2570 item 9, owner addition 8). */
class NoticeTintConfigSpec extends AnyFlatSpec with Matchers:

  private def loaded(content: String): ConfigLoadResult =
    val file = TestTemp.file("serenity-notice-tint", ".conf")
    Files.writeString(file, content)
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString))

  "The notice tint setting" should "default to subtle, with the accent bar on" in {
    AppConfig.default.surfaceConfig.noticeTint shouldBe NoticeTint.Subtle
    AppConfig.default.surfaceConfig.noticeAccentBar shouldBe true
    ConfigRegistry.defaultFor("notices.tint").map(_.rendered) shouldBe Some("subtle")
    ConfigRegistry.defaultFor("notices.accent_bar").map(_.rendered) shouldBe Some("true")
  }

  it should "be written to the reference config" in {
    ConfigRegistry.writtenKeys should contain allOf ("notices.tint", "notices.accent_bar")
  }

  it should "read each of its three values, ignoring case and surrounding space" in {
    loaded("notices.tint = off\n").config.surfaceConfig.noticeTint shouldBe NoticeTint.Off
    loaded("notices.tint =  Subtle \n").config.surfaceConfig.noticeTint shouldBe NoticeTint.Subtle
    loaded("notices.tint = strong\n").config.surfaceConfig.noticeTint shouldBe NoticeTint.Strong
  }

  it should "report an unknown value with the accepted choices and keep the default" in {
    val result = loaded("notices.tint = loud\n")
    val entry  = result.report.invalidEntries.find(_.key == "notices.tint")
    entry.map(_.value) shouldBe Some("loud")
    entry.map(_.reason).getOrElse("") should include("off, subtle or strong")
    result.config.surfaceConfig.noticeTint shouldBe NoticeTint.Subtle
  }

  "The accent bar setting" should "be read as a boolean" in {
    loaded("notices.accent_bar = true\n").config.surfaceConfig.noticeAccentBar shouldBe true
    loaded("notices.accent_bar = false\n").config.surfaceConfig.noticeAccentBar shouldBe false
  }
