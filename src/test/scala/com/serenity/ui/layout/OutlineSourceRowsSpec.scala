package com.serenity.ui.layout

import java.nio.file.Path

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4c: a book-wide outline's source rows are muted, carry their words, and cannot be clicked. */
class OutlineSourceRowsSpec extends AnyFlatSpec with Matchers:

  private val tall   = LayoutRect(0, 0, 18, 40)
  private val second = Path.of("/books/night/02.md")

  private val symbols = List(
    Symbol("02.md", SymbolKind.Source, Location(-1, 0, Some(second)), words = Some(1504)),
    Symbol("Night", SymbolKind.Heading, Location(0, 0, Some(second)), level = Some(1), words = Some(1504))
  )

  "A source row" should "be muted, with its words beside its name" in {
    val row = PanelContentResolver.outlineRowViews(tall, symbols, None).head.row

    row.plainText shouldBe "02.md"
    row.segments.map(segment => (segment.text, segment.tone)) shouldBe
      List(("02.md", OverlayTone.Muted), ("1,504", OverlayTone.Muted))
  }

  it should "not be clickable, while its headings are" in {
    val hits = OutlineSurfaceComposition.forOutline(symbols, None, tall).hitRegions

    hits.map(_.focusId.value) shouldBe List("outline-symbol-1")
  }
