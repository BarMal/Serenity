package com.serenity

import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.{LayoutEngine, ViewportSize}
import com.serenity.ui.renderer.RenderContext
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TypographyRoleSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val codeFont = TestFontSpecs.logical("Monospaced", 12f)
  private val textFont = TestFontSpecs.logical("Serif", 14f)
  private val uiFont   = TestFontSpecs.logical("SansSerif", 16f)

  "TypographyRole" should "classify buffers by content semantics" in {
    Buffer.fromString(BufferId(1), "plain").typographyRole shouldBe TypographyRole.Prose

    val markdownBuffer = Buffer.fromString(BufferId(2), "# title")
    markdownBuffer
      .copy(document = markdownBuffer.document.copy(language = Some(LanguageId.Markdown)))
      .typographyRole shouldBe TypographyRole.MarkdownSource

    val scalaBuffer = Buffer.fromString(BufferId(3), "object Main")
    scalaBuffer
      .copy(document = scalaBuffer.document.copy(language = Some(LanguageId.Scala)))
      .typographyRole shouldBe TypographyRole.Code
  }

  it should "choose runtime fonts by semantic role" in {
    val context = RenderContext(
      surface = new MockRenderSurface(20, 10),
      layout = LayoutEngine.calculateLayout(AppState.initial, ViewportSize(20, 10)),
      codeFont = codeFont,
      textFont = textFont,
      uiFont = uiFont,
      cellMetrics = TestMeasure.cellMetrics(codeFont),
      uiMetrics = TestMeasure.cellMetrics(uiFont)
    )

    context.fontForRole(TypographyRole.Code) shouldBe codeFont
    context.fontForRole(TypographyRole.Prose) shouldBe textFont
    context.fontForRole(TypographyRole.MarkdownSource) shouldBe textFont
    context.fontForRole(TypographyRole.Ui) shouldBe uiFont
  }

  it should "choose preview fonts by semantic role" in {
    val config = FontConfig(
      codeFontFamily = "Monospaced",
      textFontFamily = "Serif",
      uiFontFamily = "SansSerif",
      fontSize = 13.0f,
      textFontSize = 15.0f,
      uiFontSize = 17.0f
    )

    FontLoader.previewSpecForRole(config, TypographyRole.Code).sizePt shouldBe 13.0f
    FontLoader.previewSpecForRole(config, TypographyRole.Prose).sizePt shouldBe 15.0f
    FontLoader.previewSpecForRole(config, TypographyRole.MarkdownSource).sizePt shouldBe 15.0f
    FontLoader.previewSpecForRole(config, TypographyRole.Ui).sizePt shouldBe 17.0f
  }

  it should "apply the configured text scale multiplier to every preview font role" in {
    val config = FontConfig(
      codeFontFamily = "Monospaced",
      textFontFamily = "Serif",
      uiFontFamily = "SansSerif",
      fontSize = 13.0f,
      textFontSize = 15.0f,
      uiFontSize = 17.0f,
      textScaleMultiplier = 2.0
    )

    FontLoader.previewSpecForRole(config, TypographyRole.Code).sizePt shouldBe 26.0f
    FontLoader.previewSpecForRole(config, TypographyRole.Prose).sizePt shouldBe 30.0f
    FontLoader.previewSpecForRole(config, TypographyRole.MarkdownSource).sizePt shouldBe 30.0f
    FontLoader.previewSpecForRole(config, TypographyRole.Ui).sizePt shouldBe 34.0f
  }
end TypographyRoleSpec
