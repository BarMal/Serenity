package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.ListRowShape
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{ListRowParts, OverlayRow, OverlayRowLayout, OverlaySegment, OverlayTone}
import com.serenity.ui.theme.{TextStyle, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class OverlayListRowRendererSpec extends AnyFlatSpec with Matchers:

  private val theme    = Theme.dark
  private val font     = TestFontSpecs.logical("Monospaced", 12f)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val advances = TestMeasure.renderCaches().measuredAdvances
  private val RowY     = 2

  private val parts = ListRowParts(
    title = OverlaySegment("Copy"),
    description = Some(OverlaySegment("Copy the selection", tone = OverlayTone.Muted)),
    trailing = Some(OverlaySegment("Ctrl+C", tone = OverlayTone.Muted))
  )

  private def paint(
    surface: MockRenderSurface,
    row: OverlayRow,
    width: Int = 40,
    insetPx: Double = 0.0,
    heightRows: Int = 2
  ): Unit =
    OverlayRowPainter.renderRow(
      surface,
      x = 0,
      y = RowY,
      width = width,
      row = row,
      theme = theme,
      cursorVisible = false,
      defaultForeground = None,
      defaultBackground = None,
      font = font,
      cellMetrics = metrics,
      advances = advances,
      textInsetPx = insetPx,
      pixelHeight = Some(heightRows * metrics.lineHeight)
    )

  private def lineText(surface: MockRenderSurface, y: Int, width: Int = 40): String =
    (0 until width).map(surface.getChar(_, y)).mkString

  "OverlayRow.list" should "carry its parts in a List layout and its parts' text as its segments" in {
    val row = OverlayRow.list(parts, ListRowShape.TwoLine, selected = false)

    row.layout shouldBe OverlayRowLayout.List(ListRowShape.TwoLine, parts)
    row.segments.map(_.text) shouldBe List("Copy", "Copy the selection", "Ctrl+C")
    row.plainText shouldBe "Copy - Copy the selection - Ctrl+C"
  }

  "a two-line list row" should "paint the title and right-aligned trailing part on its first line" in {
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false))

    val first = lineText(surface, RowY)
    first should startWith("Copy ")
    first should endWith(" Ctrl+C")
  }

  it should "paint the description on its second line, from the title's left edge" in {
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false))

    lineText(surface, RowY + 1).trim shouldBe "Copy the selection"
    lineText(surface, RowY + 1) should startWith("Copy the selection")
  }

  it should "cut a description wider than the row with an ellipsis" in {
    val surface = new MockRenderSurface(12, 6, measuresText = false)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false), width = 12)

    lineText(surface, RowY + 1, width = 12) shouldBe "Copy the se…"
  }

  "a one-line list row" should "paint title, description and trailing part on one line" in {
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    paint(surface, OverlayRow.list(parts, ListRowShape.OneLine, selected = false))

    lineText(surface, RowY) shouldBe "Copy Copy the selection" + " " * 11 + "Ctrl+C"
    lineText(surface, RowY + 1).trim shouldBe ""
  }

  "a selected list row" should "make its title bold and nothing else" in {
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = true))

    val inked         = surface.styledPutStringCalls.filter(_.s.trim.nonEmpty)
    val (title, rest) = inked.partition(call => call.y == RowY && call.x < 4)

    title.map(_.s).mkString shouldBe "Copy"
    title.map(_.style).distinct shouldBe List(TextStyle.bold)
    rest.map(_.s).mkString should (include("Ctrl+C") and include("Copy the selection"))
    rest.map(_.style).distinct shouldBe List(TextStyle.normal)
  }

  "an unselected list row" should "paint no bold text" in {
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false))

    surface.styledPutStringCalls.filter(_.s.trim.nonEmpty).map(_.style).distinct shouldBe List(TextStyle.normal)
  }

  "each part of a list row" should "be clipped to the row's line, so its background cannot spill past the row" in {
    val surface = new MockRenderSurface(60, 6)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false))

    surface.rectClipCalls.toSet shouldBe Set(
      surface.RectClipCall(0, RowY, 40, 1),
      surface.RectClipCall(0, RowY + 1, 40, 1)
    )
  }

  "a measured list row's trailing part" should "end the text inset short of the row's right edge" in {
    val surface = new MockRenderSurface(60, 6)
    val insetPx = 6.0
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false), insetPx = insetPx)

    val trailing = surface.styledPutStringCalls.find(_.s == "Ctrl+C").getOrElse(fail("no trailing part"))
    val endPx    = trailing.x * metrics.charWidth + trailing.translationXPx + advances.advanceOf("Ctrl+C", font)

    endPx shouldBe (40 * metrics.charWidth - insetPx) +- 0.5
  }

  "a two-line list row's lower lines" should "be cleared from the row's own edge, not shifted in by the text inset" in {
    val surface = new MockRenderSurface(60, 8)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = true), insetPx = 6.0, heightRows = 3)

    // One fill under the first line, as wide as the row and as tall as the rest of the box, on a surface of pixels.
    val clear = surface.fillPixelRectCalls
      .find(call => call.yPx == (RowY + 1) * metrics.lineHeight)
      .getOrElse(fail("no clearing pass below the first line"))
    (clear.xPx + clear.translationXPx) shouldBe 0.0
    clear.widthPx shouldBe 40 * metrics.charWidth
    clear.heightPx shouldBe 2 * metrics.lineHeight
    surface.styledPutStringCalls.filter(call => call.y > RowY && call.s.trim.isEmpty) shouldBe empty
  }

  "a list row's clip" should "sit on the row itself, not shifted in by the text inset" in {
    val surface = new MockRenderSurface(60, 6)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = true), insetPx = 6.0)

    surface.rectClipTranslationsXPx should not be empty
    surface.rectClipTranslationsXPx.distinct shouldBe List(0.0)
  }

  "a selected list row's muted text" should "keep at least 4.5:1 against the selection in every bundled theme" in
    List(Theme.dark, Theme.light).foreach { shown =>
      val background = shown.selection.background
      val muted      = OverlayListRowRenderer.mutedOnSelection(shown, background)

      Theme.contrastRatio(muted, background) should be >= 4.5
      Theme.contrastRatio(shown.muted, background) should be < Theme.contrastRatio(muted, background)
    }

  it should "paint the description and trailing part in that colour" in {
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = true))

    val expected = OverlayListRowRenderer.mutedOnSelection(theme, theme.selection.background)
    surface.getFg(0, RowY + 1) shouldBe expected
    surface.getFg(39, RowY) shouldBe expected
  }

  "a list row being edited" should "put the caret in its trailing value, measured from where that value starts" in {
    val editing = ListRowParts(
      title = OverlaySegment("Font size"),
      description = Some(OverlaySegment("Points", tone = OverlayTone.Muted)),
      trailing = Some(OverlaySegment("18"))
    )
    val row          = OverlayRow.list(editing, ListRowShape.OneLine, selected = true)
    val beforeEnd    = row.copy(cursorColumn = Some(row.plainText.length - 1))
    val widthPx      = 40 * metrics.charWidth
    val valueStartPx = widthPx - advances.advanceOf("18", font)

    def caretX(shown: OverlayRow): Int =
      OverlayRowPainter
        .caretOf(shown, 0, 0, 40, font, metrics, advances, measuresText = true)
        .map(_.xPx)
        .getOrElse(fail("no caret"))

    caretX(beforeEnd) shouldBe math.round(valueStartPx + advances.advanceOf("1", font)).toInt +- 1
    caretX(row.copy(cursorColumn = Some(row.plainText.length))) shouldBe
      math.min(widthPx - 2, math.round(widthPx.toDouble).toInt) +- 2
  }

  "a two-line list row three cells tall" should "draw its two lines as one centred block with a 2 px gap" in {
    val surface = new MockRenderSurface(40, 8)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false), heightRows = 3)

    val padPx = (metrics.lineHeight - 2) / 2.0
    surface.styledPutStringCalls.find(_.s == "Copy").map(_.translationYPx) shouldBe Some(padPx)
    surface.styledPutStringCalls.find(_.s == "Ctrl+C").map(_.translationYPx) shouldBe Some(padPx)
    surface.styledPutStringCalls.find(_.s == "Copy the selection").map(_.translationYPx) shouldBe Some(padPx + 2.0)
  }

  it should "put an edited value's caret on the title line, where the block puts it" in {
    val editing = ListRowParts(
      title = OverlaySegment("Font size"),
      description = Some(OverlaySegment("Points", tone = OverlayTone.Muted)),
      trailing = Some(OverlaySegment("18"))
    )
    val row   = OverlayRow.list(editing, ListRowShape.TwoLine, selected = true)
    val shown = row.copy(cursorColumn = Some(row.plainText.length))
    def caretY(heightPx: Option[Int]) =
      OverlayRowPainter
        .caretOf(shown, 0, 0, 40, font, metrics, advances, measuresText = true, heightPx = heightPx)
        .map(_.yPx)

    caretY(Some(3 * metrics.lineHeight)) shouldBe caretY(None).map(_ + math.round((metrics.lineHeight - 2) / 2.0).toInt)
  }

  "a two-line list row two cells tall" should "keep its lines a cell apart, unshifted" in {
    val surface = new MockRenderSurface(40, 8)
    paint(surface, OverlayRow.list(parts, ListRowShape.TwoLine, selected = false))

    surface.styledPutStringCalls.filter(_.s.trim.nonEmpty).map(_.translationYPx).distinct shouldBe List(0.0)
  }
