package com.serenity.config

import java.nio.file.Files

import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LineNumberDividerConfigSpec extends AnyFlatSpec with Matchers:

  private def dividerIn(content: String): LineNumberDivider =
    val file = TestTemp.file("serenity-line-number-divider", ".conf")
    Files.writeString(file, content)
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString)).config.surfaceConfig.lineNumberDivider

  "editor.line_number_divider" should "be none by default and written to the reference config" in {
    AppConfig.default.surfaceConfig.lineNumberDivider shouldBe LineNumberDivider.Absent
    ConfigRegistry.writtenKeys should contain("editor.line_number_divider")
  }

  it should "read each of its values" in
    LineNumberDivider.values.foreach { divider =>
      dividerIn(s"editor.line_number_divider = ${divider.configKey}\n") shouldBe divider
    }
