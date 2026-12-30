package com.serenity.config

import java.nio.file.Files

import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1: whether the cursor readout shows, and how long the caret rests before it does. */
class ReadoutConfigSpec extends AnyFlatSpec with Matchers:

  private def load(lines: String*): ConfigLoadResult =
    val file = TestTemp.file("serenity-readout-config", ".conf")
    Files.writeString(file, lines.mkString("", "\n", "\n"))
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString))

  "The readout settings" should "default to off, resting 600 ms" in {
    AppConfig.default.interfaceConfig.readout shouldBe ReadoutConfig(enabled = false, restMillis = 600L)
  }

  it should "read both from a config file, reporting nothing" in {
    val result = load("ui.readout.enabled = true", "ui.readout.rest_ms = 900")

    result.config.interfaceConfig.readout shouldBe ReadoutConfig(enabled = true, restMillis = 900L)
    result.report.invalidEntries shouldBe Nil
    result.report.unknownKeys shouldBe Nil
    result.report.removedKeys shouldBe Nil
  }

  it should "report a negative rest and keep the default" in {
    val result = load("ui.readout.rest_ms = -1")

    result.config.interfaceConfig.readout.restMillis shouldBe 600L
    result.report.invalidEntries.map(_.key) shouldBe List("ui.readout.rest_ms")
  }

  it should "write both back" in {
    val written = ConfigFileFormat.render(AppConfig.default.withReadoutEnabled(true).withReadoutRestMillis(750L))

    written should include("ui.readout.enabled = true")
    written should include("ui.readout.rest_ms = 750")
  }
