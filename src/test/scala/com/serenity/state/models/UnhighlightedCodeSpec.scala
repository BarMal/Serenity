package com.serenity.state.models

import com.serenity.config.{AppConfig, UnhighlightedCode}
import com.serenity.lsp.model.{SemanticToken, SemanticTokenData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class UnhighlightedCodeSpec extends AnyFlatSpec with Matchers:

  private val keyword = SemanticToken(0, 0, 3, "keyword", Set.empty)

  "Code no server colours" should "be drawn plain by default, as code still waiting for its colours is" in {
    val style = AppConfig.default.languageToolsConfig.unhighlightedCode

    MissingHighlighting.lineTokens(SemanticTokensAvailability.Unavailable, 0, style) shouldBe Some(Nil)
    MissingHighlighting.lineTokens(SemanticTokensAvailability.Pending, 0, style) shouldBe Some(Nil)
  }

  it should "be left to the muted style when that is chosen" in {
    MissingHighlighting.lineTokens(SemanticTokensAvailability.Unavailable, 0, UnhighlightedCode.Muted) shouldBe None
  }

  "Code still waiting for its colours" should "not be muted, whichever style is chosen" in {
    MissingHighlighting.lineTokens(SemanticTokensAvailability.Pending, 0, UnhighlightedCode.Muted) shouldBe Some(Nil)
  }

  "Coloured code" should "keep its colours, whichever style is chosen" in {
    val coloured = SemanticTokensAvailability.Available(SemanticTokenData.from(List(keyword)))

    UnhighlightedCode.values.foreach(style =>
      MissingHighlighting.lineTokens(coloured, 0, style) shouldBe Some(List(keyword))
    )
  }
