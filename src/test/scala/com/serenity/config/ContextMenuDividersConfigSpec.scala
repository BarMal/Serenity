package com.serenity.config

import java.nio.file.Files

import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ContextMenuDividersConfigSpec extends AnyFlatSpec with Matchers:

  private def dividersIn(content: String): Boolean =
    val file = TestTemp.file("serenity-context-menu-dividers", ".conf")
    Files.writeString(file, content)
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString)).config.surfaceConfig.contextMenuDividers

  "ui.context_menu.dividers" should "be on by default and written to the reference config" in {
    AppConfig.default.surfaceConfig.contextMenuDividers shouldBe true
    ConfigRegistry.writtenKeys should contain("ui.context_menu.dividers")
  }

  it should "be read as a boolean" in {
    dividersIn("ui.context_menu.dividers = false\n") shouldBe false
    dividersIn("ui.context_menu.dividers = true\n") shouldBe true
  }
