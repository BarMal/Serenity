package com.serenity.ui.layout

import com.serenity.config.ListRowShape
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ListRowLayoutSpec extends AnyFlatSpec with Matchers:

  private val cells: String => Double = _.length.toDouble
  private val CellGap                 = 1.0

  // A proportional face: 'i' and 'l' are narrow, everything else is one 8 px cell wide.
  private val CellPx = 8.0
  private val proportional: String => Double =
    _.map(c => if c == 'i' || c == 'l' then 3.0 else CellPx).sum

  private def parts(title: String, description: Option[String] = None, trailing: Option[String] = None) =
    ListRowParts(
      title = OverlaySegment(title),
      description = description.map(text => OverlaySegment(text, tone = OverlayTone.Muted)),
      trailing = trailing.map(text => OverlaySegment(text, tone = OverlayTone.Muted))
    )

  "fit" should "keep text that fits its room" in {
    ListRowLayout.fit("Copy", 4.0, cells) shouldBe "Copy"
  }

  it should "cut text that does not fit and end it in a single ellipsis character" in {
    ListRowLayout.fit("Duplicate line", 6.0, cells) shouldBe "Dupli…"
  }

  it should "give nothing when not even the ellipsis fits" in {
    ListRowLayout.fit("Copy", 0.5, cells) shouldBe ""
  }

  it should "cut by measured width, so narrow glyphs leave room for more characters than a cell count would" in {
    val text = "illicit filling"
    val room = 6 * CellPx
    val cut  = ListRowLayout.fit(text, room, proportional)

    cut should endWith("…")
    proportional(cut) should be <= room
    cut.length should be > 6
    proportional(text.take(cut.length) + "…") should be > room
  }

  "place, two-line" should "put the title and the trailing part on line 0 and the description beneath the title" in {
    val placed = ListRowLayout.place(
      parts("Copy", Some("Copy the selection"), Some("Ctrl+C")),
      ListRowShape.TwoLine,
      width = 40.0,
      gap = CellGap,
      measure = cells
    )

    placed.title shouldBe Some(ListRowPiece("Copy", x = 0.0, line = 0))
    placed.trailing shouldBe Some(ListRowPiece("Ctrl+C", x = 34.0, line = 0))
    placed.description shouldBe Some(ListRowPiece("Copy the selection", x = 0.0, line = 1))
  }

  it should "give the description the full width of line 1, not just the room left of the trailing part" in {
    val description = "Copy the selection to the clipboard"
    val placed = ListRowLayout.place(
      parts("Copy", Some(description), Some("Ctrl+C")),
      ListRowShape.TwoLine,
      width = 36.0,
      gap = CellGap,
      measure = cells
    )

    placed.description shouldBe Some(ListRowPiece(description, x = 0.0, line = 1))
  }

  it should "cut a description wider than the row with an ellipsis" in {
    val placed = ListRowLayout.place(
      parts("Copy", Some("Copy the selection to the clipboard"), None),
      ListRowShape.TwoLine,
      width = 12.0,
      gap = CellGap,
      measure = cells
    )

    placed.description shouldBe Some(ListRowPiece("Copy the se…", x = 0.0, line = 1))
  }

  it should "cut the trailing part before the title when line 0 runs out of room" in {
    val placed = ListRowLayout.place(
      parts("Toggle word wrap", None, Some("Ctrl+Alt+W")),
      ListRowShape.TwoLine,
      width = 22.0,
      gap = CellGap,
      measure = cells
    )

    placed.title shouldBe Some(ListRowPiece("Toggle word wrap", x = 0.0, line = 0))
    placed.trailing shouldBe Some(ListRowPiece("Ctrl…", x = 17.0, line = 0))
  }

  it should "drop the trailing part and cut the title last, once the title alone is wider than the row" in {
    val placed = ListRowLayout.place(
      parts("Toggle word wrap", Some("Wrap long lines"), Some("Ctrl+Alt+W")),
      ListRowShape.TwoLine,
      width = 10.0,
      gap = CellGap,
      measure = cells
    )

    placed.title shouldBe Some(ListRowPiece("Toggle wo…", x = 0.0, line = 0))
    placed.trailing shouldBe None
    placed.description shouldBe Some(ListRowPiece("Wrap long…", x = 0.0, line = 1))
  }

  "place, one-line" should "set the description beside the title and right-align the trailing part" in {
    val placed = ListRowLayout.place(
      parts("Copy", Some("Copy the selection"), Some("Ctrl+C")),
      ListRowShape.OneLine,
      width = 40.0,
      gap = CellGap,
      measure = cells
    )

    placed.title shouldBe Some(ListRowPiece("Copy", x = 0.0, line = 0))
    placed.description shouldBe Some(ListRowPiece("Copy the selection", x = 5.0, line = 0))
    placed.trailing shouldBe Some(ListRowPiece("Ctrl+C", x = 34.0, line = 0))
  }

  it should "cut the description first, leaving the trailing part whole" in {
    val placed = ListRowLayout.place(
      parts("Copy", Some("Copy the selection"), Some("Ctrl+C")),
      ListRowShape.OneLine,
      width = 20.0,
      gap = CellGap,
      measure = cells
    )

    placed.title shouldBe Some(ListRowPiece("Copy", x = 0.0, line = 0))
    placed.trailing shouldBe Some(ListRowPiece("Ctrl+C", x = 14.0, line = 0))
    placed.description shouldBe Some(ListRowPiece("Copy th…", x = 5.0, line = 0))
  }

  it should "drop the description, then cut the trailing part, before it touches the title" in {
    val placed = ListRowLayout.place(
      parts("Copy", Some("Copy the selection"), Some("Ctrl+C")),
      ListRowShape.OneLine,
      width = 9.0,
      gap = CellGap,
      measure = cells
    )

    placed.title shouldBe Some(ListRowPiece("Copy", x = 0.0, line = 0))
    placed.description shouldBe None
    placed.trailing shouldBe Some(ListRowPiece("Ctr…", x = 5.0, line = 0))
  }

  it should "cut the title only once nothing else is left" in {
    val placed = ListRowLayout.place(
      parts("Duplicate line", Some("Duplicate the line"), Some("Ctrl+D")),
      ListRowShape.OneLine,
      width = 8.0,
      gap = CellGap,
      measure = cells
    )

    placed shouldBe ListRowPlacement(
      title = Some(ListRowPiece("Duplica…", x = 0.0, line = 0)),
      description = None,
      trailing = None
    )
  }

  it should "place parts a row does not have as absent" in {
    val placed = ListRowLayout.place(parts("Copy"), ListRowShape.OneLine, width = 40.0, gap = CellGap, measure = cells)

    placed shouldBe ListRowPlacement(Some(ListRowPiece("Copy", x = 0.0, line = 0)), None, None)
  }

  it should "lay out by measured pixels on a measuring surface, with the gap one cell wide" in {
    val placed = ListRowLayout.place(
      parts("lint", Some("list links"), Some("F8")),
      ListRowShape.OneLine,
      width = 30 * CellPx,
      gap = CellPx,
      measure = proportional
    )

    val titleWidth = proportional("lint")
    placed.title shouldBe Some(ListRowPiece("lint", x = 0.0, line = 0))
    placed.description shouldBe Some(ListRowPiece("list links", x = titleWidth + CellPx, line = 0))
    placed.trailing shouldBe Some(ListRowPiece("F8", x = 30 * CellPx - proportional("F8"), line = 0))
  }

  it should "start the description after the title as it is drawn, measured by titleMeasure" in {
    val placed = ListRowLayout.place(
      parts("Copy", Some("Copy the selection"), None),
      ListRowShape.OneLine,
      width = 40.0,
      gap = CellGap,
      measure = cells,
      titleMeasure = Some(text => cells(text) + 2.0)
    )

    placed.title shouldBe Some(ListRowPiece("Copy", x = 0.0, line = 0))
    placed.description.map(_.x) shouldBe Some(6.0 + CellGap)
  }

  private def offsets(shape: ListRowShape, heightPx: Double, lineHeightPx: Double): (Double, Double) =
    (
      ListRowLayout.lineOffsetPx(shape, heightPx, lineHeightPx, line = 0),
      ListRowLayout.lineOffsetPx(shape, heightPx, lineHeightPx, line = 1)
    )

  "lineOffsetPx" should "centre a two-line block, with a 2 px gap between its lines, in a box with room for it" in {
    offsets(ListRowShape.TwoLine, heightPx = 48.0, lineHeightPx = 16.0) shouldBe (7.0, 9.0)
    offsets(ListRowShape.TwoLine, heightPx = 72.0, lineHeightPx = 24.0) shouldBe (11.0, 13.0)
  }

  it should "leave the lines a cell apart in a box with no room for the gap" in {
    offsets(ListRowShape.TwoLine, heightPx = 32.0, lineHeightPx = 16.0) shouldBe (0.0, 0.0)
    offsets(ListRowShape.OneLine, heightPx = 48.0, lineHeightPx = 16.0) shouldBe (0.0, 0.0)
  }
