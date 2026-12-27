package com.serenity.config

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A file in the flat format used to be read with one parse of the config library per line, 200 of them for the file
  * the app writes. It is now read with one, which must give exactly what the line-by-line reading gives, or decline and
  * leave the file to it.
  */
class LegacyConfigParseSpec extends AnyFlatSpec with Matchers:

  private val defaultConfig = Files.readString(Paths.get("docs", "default-config.conf"), StandardCharsets.UTF_8)

  private def entries(content: String) =
    LegacyConfigLines.entries(content).getOrElse(fail(s"not a flat file: ${content.take(80)}"))

  private def readsAsLineByLine(content: String): Unit =
    val lineByLine = LegacyConfigParse.lineByLine(entries(content))
    val read       = LegacyConfigParse(content).getOrElse(fail("not read"))
    withClue(content.take(200)) {
      read shouldBe lineByLine
      ConfigManager.parseConfigResult(read, ConfigMigrations.installed) shouldBe
        ConfigManager.parseConfigResult(lineByLine, ConfigMigrations.installed)
    }

  private def inOnePass(content: String): Unit =
    withClue(content.take(200))(LegacyConfigParse.onePass(entries(content)).isDefined shouldBe true)
    readsAsLineByLine(content)

  private def declined(content: String): Unit =
    withClue(content.take(200))(LegacyConfigParse.onePass(entries(content)) shouldBe None)
    readsAsLineByLine(content)

  "Reading a flat config file" should "read the file the app writes in one pass, to what line by line gives" in
    inOnePass(defaultConfig)

  it should "read an older file with changed settings, lists, quoting and escapes in one pass the same way" in
    inOnePass(
      defaultConfig
        .replace("config.version = 4", "config.version = 3")
        .replace("typography.prose.family = \"Noto Sans\"", "typography.prose.family = SansSerif")
        .replace("ui.summon.modifiers = \"alt+shift\"", "ui.summon.modifiers = \"ctrl+alt\"")
        .replace("spellcheck.words = []", "spellcheck.words = [\"Serenity\", \"o\\\"clock\", \"tab\\there\"]")
        .replace("editor.tab_size = 4", "editor.tab_size = 2")
        .replace("editor.word_wrap = true", "editor.word_wrap = false")
        .replace("ui.render.fps = 60", "ui.render.fps = 30") +
        "hotkey.save = [\"ctrl+shift+f12\"]\n"
    )

  it should "report the same diagnostics, naming the same keys, as line by line" in
    inOnePass(
      "config.version = 4\neditor.tab_size = banana\neditor.no_such_setting = 1\ndisplay.word_count = true\n" +
        "hotkey.no_such_action = [\"ctrl+x\"]\nhotkey.save = [\"ctrl+alt+s\"]\nui.summon.modifiers = \"ctrl+alt\"\n"
    )

  it should "read CRLF line ends and # comments in one pass the same way" in
    inOnePass("# a comment\r\neditor.tab_size = 2\r\n\r\n# another\r\neditor.word_wrap = false\r\n")

  it should "drop a null value as line by line does" in
    inOnePass("editor.tab_size = 2\nui.summon.lock = null\n")

  it should "leave a key written twice to line by line, which keeps the last where the file merges objects" in {
    declined("editor.tab_size = 2\neditor.tab_size = 4\n")
    declined("lsp.servers = {a = 1}\nlsp.servers = {b = 2}\n")
  }

  it should "leave substitutions to line by line, whether they refer to earlier or later lines" in {
    declined("editor.tab_size = 2\neditor.indent = ${editor.tab_size}\n")
    declined("editor.indent = ${editor.tab_size}\neditor.tab_size = 2\n")
    declined("editor.indent = ${?editor.tab_size}\n")
  }

  it should "leave a line the config library rejects to line by line, which keeps its raw text" in {
    declined("editor.tab_size = 2\nui.theme.name = solar, dark\n")
    declined("editor.tab_size = 2\nui.theme.name = \"unterminated\n")
    LegacyConfigParse("editor.tab_size = 2\nui.theme.name = \"unterminated\n")
      .getOrElse(fail("not read"))
      .getString("\"ui.theme.name\"") shouldBe "\"unterminated"
  }

  it should "leave a value that would run into the next line, or define another key, to line by line" in {
    declined("spellcheck.words = [\"a\",\nspellcheck.languages = \"b\"]\n")
    declined("editor.tab_size = 2, editor.word_wrap = false\n")
    declined("editor.tab_size = {\nui.summon.lock = space }\n")
  }
