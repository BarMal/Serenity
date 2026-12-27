package com.serenity.config

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The scan reads the render keys without the config library, so the peek can choose the toolkit before the library's
  * cold first parse. Whenever it answers, it must answer what the parse would; anything outside the flat subset the app
  * writes is the parse's to read.
  */
class RenderKeysScanSpec extends AnyFlatSpec with Matchers:

  private val defaultConfig = Files.readString(Paths.get("docs", "default-config.conf"), StandardCharsets.UTF_8)

  private def parsed(content: String): RenderStartupSettings =
    val path: Path = TestTemp.file("serenity-render-scan", ".conf")
    Files.writeString(path, content, StandardCharsets.UTF_8)
    RenderBackendPeek.read(path).unsafeRunSync()

  private def scanned(content: String): Option[RenderStartupSettings] = RenderBackendPeek.scan(content)

  private def answersAsTheParse(content: String): Unit =
    withClue(content.take(200)) {
      scanned(content) shouldBe Some(parsed(content))
    }

  private def leavesToTheParse(content: String): Unit =
    withClue(content.take(200))(scanned(content) shouldBe None)

  private def withRenderLines(lines: String*): String =
    defaultConfig.linesIterator.filterNot(_.startsWith("ui.render.")).mkString("", "\n", "\n") +
      lines.mkString("", "\n", "\n")

  "The render keys scan" should "answer as the parse does for the file the app writes" in
    answersAsTheParse(defaultConfig)

  it should "answer as the parse does for bare and quoted values" in {
    answersAsTheParse(
      withRenderLines(
        "ui.render.backend = skia",
        "ui.render.wayland = xwayland",
        "ui.render.skia_vsync = true",
        "ui.render.skia_frames = picture"
      )
    )
    answersAsTheParse(withRenderLines("ui.render.backend = \"skia-raster\"", "ui.render.wayland = \"xwayland\""))
    answersAsTheParse(withRenderLines("ui.render.backend = vulkan", "ui.render.skia_vsync = sometimes"))
    answersAsTheParse(withRenderLines("ui.render.backend = \"\""))
  }

  it should "answer as the parse does for another spelling of a key, or another case" in {
    answersAsTheParse(withRenderLines("render.backend = skia"))
    answersAsTheParse(withRenderLines("UI.Render.Backend = skia"))
  }

  it should "answer as the parse does for whitespace, CRLF line ends and # comments" in {
    answersAsTheParse("  ui.render.backend   =   skia  \r\n# a comment\r\n\tui.render.wayland=xwayland\r\n")
    answersAsTheParse("# only a comment before it\n\nui.render.skia_vsync = true\n")
  }

  it should "take the last of a key written twice, as the parse does" in {
    answersAsTheParse("ui.render.backend = skia\nui.render.backend = skia-raster\n")
    answersAsTheParse("ui.render.skia_vsync = true\neditor.tab_size = 2\nui.render.skia_vsync = false\n")
  }

  it should "leave two spellings of one setting to the parse, whose order between them is not the file's" in
    leavesToTheParse("render.backend = skia\nui.render.backend = skia-raster\n")

  it should "leave a file outside the flat subset to the parse" in
    List(
      "ui.render.backend: skia\n",
      "// a comment\nui.render.backend = skia\n",
      "\uFEFFui.render.backend = skia\n",
      "include \"other.conf\"\nui.render.backend = skia\n",
      "ui {\n  render {\n    backend = skia\n  }\n}\n",
      "ui.render.backend = skia\nui.render.fps += 1\n",
      "ui.render.backend = \"\"\"skia\n\"\"\"\n",
      ""
    ).foreach(leavesToTheParse)

  it should "leave a render value outside the plain subset to the parse" in
    List(
      "ui.render.backend = ${other}\nother = skia\n",
      "ui.render.backend = \"sk\\u0069a\"\n",
      "ui.render.backend = skia # trailing comment\n",
      "ui.render.backend = skia // trailing comment\n",
      "ui.render.backend = null\n",
      "ui.render.backend =\n",
      "ui.render.skia_vsync = 1\n",
      "ui.render.backend = [skia]\n",
      "ui.render.backend = sk ia\n"
    ).foreach(leavesToTheParse)

  it should "leave any substitution in the file to the parse, even outside the render keys" in
    leavesToTheParse("editor.tab_size = ${size}\nsize = 2\nui.render.backend = skia\n")

  it should "never answer differently from the parse, whatever the content" in
    List(
      defaultConfig,
      withRenderLines("ui.render.backend = skia"),
      "ui.render.backend = skia\n",
      "ui.render.backend: skia\n",
      "\uFEFFui.render.backend = skia\n",
      "ui.render.backend = ${other}\nother = skia\n",
      "render.backend = skia\nui.render.backend = skia-raster\n",
      "ui.render.backend = null\n",
      "editor.tab_size = 2\n"
    ).foreach(content => withClue(content.take(200))(scanned(content).forall(_ == parsed(content)) shouldBe true))
