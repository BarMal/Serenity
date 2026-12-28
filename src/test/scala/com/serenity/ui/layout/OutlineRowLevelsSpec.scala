package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S1: the outline shows a heading by its title alone, indented by its level below the document's shallowest
  * heading, so its shape reads at a glance. Other kinds keep their kind word, and a symbol with no level is not
  * indented.
  */
class OutlineRowLevelsSpec extends AnyFlatSpec with Matchers:

  private val tall   = LayoutRect(0, 0, 30, 40)
  private val square = LayoutRect(0, 0, 20, 20)

  private def heading(name: String, line: Int, level: Int) =
    Symbol(name, SymbolKind.Heading, Location(line, 0), level = Some(level))

  private def rows(rect: LayoutRect, symbols: List[Symbol], active: Option[Location] = None): List[String] =
    PanelContentResolver.outlineRowViews(rect, symbols, active).map(_.row.plainText)

  "The outline" should "indent each heading two cells per level below the shallowest" in {
    val symbols = List(heading("Part One", 0, 1), heading("Arrival", 5, 2), heading("Night", 9, 3))

    rows(tall, symbols) shouldBe List("Part One", "  Arrival", "    Night")
  }

  it should "count levels from the document's shallowest heading, not from level one" in {
    val symbols = List(heading("Arrival", 0, 2), heading("Night", 4, 3), heading("Morning", 8, 2))

    rows(tall, symbols) shouldBe List("Arrival", "  Night", "Morning")
  }

  it should "keep the active marker ahead of the indent" in {
    val symbols = List(heading("Part One", 0, 1), heading("Arrival", 5, 2))

    rows(tall, symbols, Some(Location(5, 0))) shouldBe List("Part One", ">   Arrival")
  }

  it should "keep the kind word on symbols that are not headings, and not indent a symbol with no level" in {
    val symbols = List(
      heading("Part One", 0, 1),
      heading("Arrival", 5, 2),
      Symbol("2:1", SymbolKind.Bookmark, Location(6, 0)),
      Symbol("Opening", SymbolKind.Section, Location(8, 0))
    )

    rows(tall, symbols) shouldBe List("Part One", "  Arrival", "Bookmark 2:1", "Section Opening")
  }

  it should "indent headings by level in square geometry too" in {
    val symbols = List(heading("Part One", 0, 1), heading("Arrival", 5, 2))

    rows(square, symbols) shouldBe List("Part One", "  Arrival")
  }
