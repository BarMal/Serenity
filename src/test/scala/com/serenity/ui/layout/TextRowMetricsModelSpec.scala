package com.serenity.ui.layout

import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Pins every public answer of [[TextRowMetrics]] to a model written as plain sums over the rows above, across
  * randomised cell and measured layouts: heights of zero, height and space tables of different lengths, and rows past
  * the end of every table. The metrics are built once per pane pass on every frame, so their internals get tuned; this
  * keeps what they answer fixed.
  */
class TextRowMetricsModelSpec extends AnyFlatSpec with Matchers:

  final private case class Model(metrics: TextRowMetrics):
    import metrics.*

    private val rowCount     = Seq(rowHeightsPx.length, rowSpaceBeforePx.length, rowSpaceAfterPx.length).max
    private val cellRowPx    = math.max(1, rowLineHeightPx)
    private val hasSpace     = (rowSpaceBeforePx ++ rowSpaceAfterPx).exists(_ > 0)
    private val stacked      = usesMeasuredLayout || hasSpace
    private val contentTopPx = gridMetrics.toPixelY(contentRect.y)

    private def before(row: Int): Int = if row < rowSpaceBeforePx.length then rowSpaceBeforePx(row) else 0
    private def after(row: Int): Int  = if row < rowSpaceAfterPx.length then rowSpaceAfterPx(row) else 0

    private def textBox(row: Int): Int =
      if !usesMeasuredLayout then cellRowPx
      else math.max(1, if row < rowHeightsPx.length then rowHeightsPx(row) else rowLineHeightPx)

    private def bandsAbove(row: Int): Int = (0 until row).map(r => before(r) + textBox(r) + after(r)).sum

    private def relativeTextTop(row: Int): Int =
      if row < rowCount then bandsAbove(row) + before(row)
      else bandsAbove(rowCount) + (row - rowCount) * (if usesMeasuredLayout then rowLineHeightPx else cellRowPx)

    private def absolute(relativePx: Int): Int =
      if usesMeasuredLayout then contentTopPx + relativePx
      else gridMetrics.toPixelY(contentRect.y + relativePx / cellRowPx)

    def rowHeightPx(row: Int): Int =
      if !usesMeasuredLayout then gridMetrics.lineHeight
      else if row < rowHeightsPx.length && rowHeightsPx(row) > 0 then rowHeightsPx(row)
      else rowLineHeightPx

    def lineTopPx(row: Int): Int =
      if stacked then absolute(relativeTextTop(row)) else gridMetrics.toPixelY(contentRect.y + row)

    def bandTopPx(row: Int): Int =
      if stacked && row < rowCount then absolute(bandsAbove(row)) else lineTopPx(row)

    def bandBottomPx(row: Int): Int =
      if stacked && row < rowCount then absolute(bandsAbove(row + 1)) else lineTopPx(row) + rowHeightPx(row)

    def screenRow(row: Int): Int =
      if usesMeasuredLayout || !hasSpace then contentRect.y + row
      else contentRect.y + relativeTextTop(row) / cellRowPx

    def lineFits(row: Int): Boolean =
      if stacked then lineTopPx(row) < gridMetrics.toPixelY(contentRect.bottom) else row < contentRect.height

    def lineVisible(row: Int, viewportHeightCells: Int): Boolean =
      if usesMeasuredLayout then
        val top = lineTopPx(row)
        top >= contentTopPx && top < gridMetrics.toPixelY(contentRect.bottom) &&
        top < gridMetrics.toPixelY(viewportHeightCells)
      else
        val screen = screenRow(row)
        screen >= 0 && screen < contentRect.bottom && screen < viewportHeightCells

    // The last row whose band starts at or above the pixel, clamped to the rows there are.
    private def bandAt(relativePx: Int): Int =
      if !stacked then math.max(0, rowCount - 1)
      else
        val starts     = (0 to rowCount).map(bandsAbove)
        val firstBelow = starts.indexWhere(_ > relativePx)
        math.max(0, if firstBelow < 0 then rowCount - 1 else firstBelow - 1)

    def visualRowAt(pixelY: Int): Int =
      if !usesMeasuredLayout && !hasSpace then math.max(0, gridMetrics.toRow(pixelY) - contentRect.y)
      else if usesMeasuredLayout && rowHeightsPx.isEmpty && !hasSpace then
        math.max(0, (pixelY - contentTopPx) / cellRowPx)
      else bandAt(pixelY - contentTopPx)

    def visualRowAtScreenRow(screenRowIndex: Int): Int =
      if !hasSpace then math.max(0, screenRowIndex - contentRect.y)
      else bandAt((screenRowIndex - contentRect.y) * cellRowPx)

  private def randomMetrics(random: Random): TextRowMetrics =
    val rows     = random.nextInt(12)
    val measured = random.nextBoolean()
    def table(entry: => Int): Vector[Int] =
      if random.nextInt(3) == 0 then Vector.empty else Vector.fill(random.nextInt(rows + 2))(entry)
    TextRowMetrics(
      contentRect = LayoutRect(0, random.nextInt(4), 100, 1 + random.nextInt(200)),
      gridMetrics = CellMetrics(charWidth = 8, lineHeight = if random.nextBoolean() then 1 else 16, ascent = 1),
      rowLineHeightPx = Seq(1, 16, 20)(random.nextInt(3)),
      usesMeasuredLayout = measured,
      rowHeightsPx = table(if random.nextInt(4) == 0 then 0 else 10 + random.nextInt(31)),
      rowSpaceBeforePx = table(if random.nextBoolean() then 0 else random.nextInt(13)),
      rowSpaceAfterPx = table(if random.nextBoolean() then 0 else random.nextInt(13))
    )

  "TextRowMetrics" should "answer every question as sums over the rows above it do" in {
    val random = new Random(3073L)
    (1 to 3000).foreach { _ =>
      val metrics = randomMetrics(random)
      val model   = Model(metrics)
      val rows    = 0 to 16
      withClue(metrics) {
        rows.map(metrics.rowHeightPx) shouldBe rows.map(model.rowHeightPx)
        rows.map(metrics.lineTopPx) shouldBe rows.map(model.lineTopPx)
        rows.map(metrics.bandTopPx) shouldBe rows.map(model.bandTopPx)
        rows.map(metrics.bandBottomPx) shouldBe rows.map(model.bandBottomPx)
        rows.map(metrics.screenRow) shouldBe rows.map(model.screenRow)
        rows.map(metrics.lineFits) shouldBe rows.map(model.lineFits)
        rows.map(metrics.lineVisible(_, 40)) shouldBe rows.map(model.lineVisible(_, 40))
        val pixels = -5 to 400 by 3
        pixels.map(metrics.visualRowAt) shouldBe pixels.map(model.visualRowAt)
        val screenRows = -1 to 60
        screenRows.map(metrics.visualRowAtScreenRow) shouldBe screenRows.map(model.visualRowAtScreenRow)
      }
    }
  }
