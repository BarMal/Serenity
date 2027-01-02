package com.serenity.ui.renderer

import com.serenity.config.ListRowShape
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{FramePixels, SkiaFrames}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A one-line row is a row of the code font's grid with the UI font's text in it, and the two fonts' baselines differ.
  * What a person sees as the middle of a line of text is the middle of its capitals.
  */
class RowTextCentringSpec extends AnyFlatSpec with Matchers:

  private val gridFont = BundledFontSpecs.monaspaceNeon(14.0f)
  private val uiFont   = BundledFontSpecs.interSubset(14.0f)
  private val metrics  = TestMeasure.cellMetrics(gridFont)
  private val width    = 20
  private val advances =
    MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())
  private val row = 1

  /** `drawn` in the middle of three rows, with two cells to spare on its right. */
  private def picture(drawn: OverlayRow, scale: Int, insetPx: Double = 0.0): FramePixels =
    val (widthPx, heightPx) = ((width + 2) * metrics.charWidth, 3 * metrics.lineHeight)
    val frame               = SkiaFrames.newFrame(widthPx * scale, heightPx * scale)
    val surface = SkiaFrames.surfaceOver(
      frame,
      metrics,
      gridFont,
      widthPx,
      heightPx,
      scale.toDouble,
      persists = false,
      TestMeasure.renderCaches()
    )
    surface.text.setFont(uiFont)
    OverlayRowPainter.renderRow(
      surface,
      0,
      row,
      width,
      drawn,
      Theme.default,
      cursorVisible = false,
      defaultForeground = Some(RenderColor.White),
      defaultBackground = Some(RenderColor.Black),
      font = uiFont,
      cellMetrics = metrics,
      advances = advances,
      textInsetPx = insetPx
    )
    surface.flush()
    frame

  private def points(frame: FramePixels): Seq[(Int, Int)] =
    for y <- 0 until frame.heightPx; x <- 0 until frame.widthPx yield (x, y)

  /** The device rows the row's text leaves ink in, `scale` of them to a logical pixel. A baseline is a whole logical
    * pixel, so the two sides can differ by one.
    */
  private def inkOf(drawn: OverlayRow, scale: Int): (Int, Int) =
    val frame = picture(drawn, scale)
    val inked = points(frame).collect { case (x, y) if (frame.rgbAt(x, y) & 0xff) > 0x80 => y }
    (inked.min, inked.max + 1)

  private val capitals = "HEH"

  private val rows: List[(String, OverlayRow)] = List(
    "a plain row"          -> OverlayRow(capitals),
    "a row with its caret" -> OverlayRow(capitals, cursorColumn = Some(3)),
    "a menu row with its key" -> OverlayRow(
      capitals,
      segments = List(OverlaySegment(capitals), OverlaySegment("H")),
      layout = OverlayRowLayout.Split
    ),
    "a tab" -> OverlayRow(
      capitals,
      segments = List(OverlaySegment(capitals, allocatedWidth = Some(8))),
      layout = OverlayRowLayout.Distributed
    ),
    "a row of segments" -> OverlayRow(capitals, segments = List(OverlaySegment(capitals), OverlaySegment("H")))
  )

  "The capitals of a one-line row" should "be in the middle of it, but for a pixel that a descender needs" in {
    for (name, drawn) <- rows; scale <- List(1, 2) do
      val (top, bottom)  = inkOf(drawn, scale)
      val (above, below) = (top - metrics.lineHeight * scale, 2 * metrics.lineHeight * scale - bottom)
      withClue(s"$name at ${scale}x, $above above and $below below: ") {
        (above - below) should be <= scale
        (below - above) should be <= 2 * scale
      }
  }

  it should "leave the row's descenders room" in {
    for (name, drawn) <- List("a plain row" -> OverlayRow("Hgjpqy")); scale <- List(1, 2) do
      val (_, bottom) = inkOf(drawn, scale)
      withClue(s"$name at ${scale}x: ")(bottom should be <= 2 * metrics.lineHeight * scale)
  }

  "The letter that chooses a menu row" should "be underlined where it stands, leaving its neighbours alone" in {
    val label = "Navigate Forward"
    val at    = label.indexOf('w')
    def menuRow(mnemonic: Option[Int]): OverlayRow = OverlayRow(
      label,
      segments = List(OverlaySegment(label, mnemonic = mnemonic), OverlaySegment("F2")),
      layout = OverlayRowLayout.Split
    )
    for scale <- List(1, 2) do
      val (plain, marked) = (picture(menuRow(None), scale), picture(menuRow(Some(at)), scale))
      val changed         = points(plain).filter((x, y) => plain.rgbAt(x, y) != marked.rgbAt(x, y))
      val left            = advances.advanceOf(label.take(at), uiFont) * scale
      val right           = advances.advanceOf(label.take(at + 1), uiFont) * scale
      withClue(s"at ${scale}x: ") {
        changed should not be empty
        changed.map(_._1).min.toFloat should be >= left - scale
        changed.map(_._1).max.toFloat should be <= right + scale
        (changed.map(_._1).max - changed.map(_._1).min).toFloat should be > (right - left) / 2
      }
  }

  "The rule under a list row's matched letters" should "stand clear below them" in {
    def listed(matches: Vector[Int]): OverlayRow = OverlayRow.list(
      ListRowParts(title = OverlaySegment(capitals), titleMatches = matches),
      ListRowShape.OneLine,
      selected = false
    )
    for scale <- List(1, 2) do
      val (plain, marked) = (picture(listed(Vector.empty), scale), picture(listed(Vector(0, 1)), scale))
      val changed         = points(plain).collect { case (x, y) if plain.rgbAt(x, y) != marked.rgbAt(x, y) => y }
      val (_, bottom)     = inkOf(listed(Vector.empty), scale)
      withClue(s"at ${scale}x, letters end at $bottom: ") {
        changed should not be empty
        changed.min should be >= bottom
        changed.max should be < 2 * metrics.lineHeight * scale
      }
  }

  "A selected row" should "fill its own cells and no more" in {
    val selected = OverlayRow(
      "Paste",
      selected = true,
      segments = List(OverlaySegment("Paste", selected = true), OverlaySegment("Ctrl+V", selected = true)),
      layout = OverlayRowLayout.Split
    )
    for scale <- List(1, 2) do
      val frame = picture(selected, scale, insetPx = 3.0)
      val blank = frame.rgbAt(0, 0)
      withClue(s"at ${scale}x: ") {
        points(frame).filter((x, y) =>
          x >= width * metrics.charWidth * scale && frame.rgbAt(x, y) != blank
        ) shouldBe empty
      }
  }
