package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S3: the outline shows each section's word count right-aligned beside its heading. The row's plain text stays
  * the heading alone, so hit-testing and screen readers read the title.
  */
class OutlineWordCountRowsSpec extends AnyFlatSpec with Matchers:

  private val tall = LayoutRect(0, 0, 18, 40)

  private def heading(name: String, line: Int, level: Int, words: Option[Int]) =
    Symbol(name, SymbolKind.Heading, Location(line, 0), level = Some(level), words = words)

  private val symbols =
    List(heading("Part One", 0, 1, Some(1204)), heading("Arrival", 5, 2, Some(9)), heading("Notes", 9, 2, None))

  "An outline row" should "set a heading's count right-aligned beside its indented title" in {
    val rows = PanelContentResolver.outlineRowViews(tall, symbols, None).map(_.row)

    rows.map(_.plainText) shouldBe List("Part One", "  Arrival", "  Notes")
    rows.map(_.layout) shouldBe List(OverlayRowLayout.Split, OverlayRowLayout.Split, OverlayRowLayout.Plain)
    rows.map(_.segments.map(_.text)) shouldBe List(List("Part One", "1,204"), List("  Arrival", "9"), Nil)
  }

  it should "keep the active marker on the title side" in {
    val rows = PanelContentResolver.outlineRowViews(tall, symbols, Some(Location(5, 0))).map(_.row)

    rows(1).segments.map(_.text) shouldBe List(">   Arrival", "9")
  }

  "The outline's paint plan" should "carry the count to the painter as a split row" in {
    val boxes = OutlineSurfaceComposition.forOutline(symbols, None, tall).paintBoxes

    boxes.map(_.layout).take(2) shouldBe List(SurfacePaintLayout.Split, SurfacePaintLayout.Split)
    boxes.head.segments.map(_.text) shouldBe List("Part One", "1,204")
    boxes.head.text shouldBe Some("Part One")
  }
