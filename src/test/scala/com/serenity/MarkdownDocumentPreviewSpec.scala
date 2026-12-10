package com.serenity

import com.serenity.markdown.{MarkdownDocumentPreview, MarkdownPreviewCache}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MarkdownDocumentPreviewSpec extends AnyFlatSpec with Matchers:

  // Shared across every test in this spec (issue #1677): `MarkdownDocumentPreview`'s caches are instance-scoped, not a
  // JVM-wide singleton, so one real instance is threaded through the calls, as a `StateManager`'s
  // `RenderCaches.markdownPreviewCache` is through its own renders.
  private val cache = MarkdownPreviewCache()

  "MarkdownDocumentPreview" should "format markdown tables for panel preview rendering as closed box tables" in {
    val rows = MarkdownDocumentPreview.renderInlineLines(
      Vector(
        "| Task | Owner |",
        "| ---- | ----- |",
        "| Ship | Codex |",
        "| Test longer | QA |"
      ),
      cache = cache
    )

    rows shouldBe Vector(
      "\u250c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u252c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2510",
      "\u2502 Task        \u2502 Owner \u2502",
      "\u251c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u253c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2524",
      "\u2502 Ship        \u2502 Codex \u2502",
      "\u2502 Test longer \u2502 QA    \u2502",
      "\u2514\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2534\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2518"
    )
    rows.mkString("\n") should not include "| ---- | ----- |"
  }

  it should "map inline preview rows back to their source lines" in {
    val lines = Vector(
      "Before",
      "| Task | Owner |",
      "| ---- | ----- |",
      "| Ship | Codex |",
      "After"
    )

    val preview = MarkdownDocumentPreview.renderInlineDocument(lines, cache = cache)

    preview.map(_.text) shouldBe Vector(
      "Before",
      "\u250c\u2500\u2500\u2500\u2500\u2500\u2500\u252c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2510",
      "\u2502 Task \u2502 Owner \u2502",
      "\u251c\u2500\u2500\u2500\u2500\u2500\u2500\u253c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2524",
      "\u2502 Ship \u2502 Codex \u2502",
      "\u2514\u2500\u2500\u2500\u2500\u2500\u2500\u2534\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2518",
      "After"
    )
    preview.map(_.sourceLine) shouldBe Vector(Some(0), None, Some(1), Some(2), Some(3), None, Some(4))
  }

end MarkdownDocumentPreviewSpec
