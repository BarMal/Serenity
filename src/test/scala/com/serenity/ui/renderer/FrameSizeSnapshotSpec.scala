package com.serenity.ui.renderer

import com.serenity.PersistedFrameFixture
import com.serenity.state.models.{AppState, CursorPosition}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame is laid out for the size it is drawn at (#3079). A window learns a new size from its canvas at once and
  * publishes the grid for it when the canvas's resize event is handled, so for a moment the two disagree; on X a late
  * first size even moves the canvas back and forth (#3103). A frame drawn then took its surface from one and its layout
  * from the other: the old layout inside a surface of the new size, or the new layout cut off on one of the old.
  */
class FrameSizeSnapshotSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val state: AppState =
    stateOf((0 until 60).map(row => s"line $row").mkString("\n"), CursorPosition(2, 3), dirty = false)

  private val (smallW, smallH) = (logicalW - 120, logicalH - 80)

  private def gridFor(widthPx: Int, heightPx: Int): ViewportSize = cellMetrics.viewportSize(widthPx, heightPx)

  /** A target drawn at `widthPx` by `heightPx` whose published grid is `grid`. */
  private def target(grid: ViewportSize, widthPx: Int, heightPx: Int): FakeRenderTarget =
    new FakeRenderTarget(cellMetrics, grid, widthPx, heightPx, DeviceScale(1.0, 1.0))

  private def fullFrame(target: FakeRenderTarget): FrameImage =
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      target,
      codeFont,
      textFont,
      uiFont,
      TestMeasure.cellMetrics(uiFont),
      None,
      repaintOnFlush = true,
      surfaces = SkiaRasterSurfaceFactory
    )
    target.published.last.image

  private def overlaidFrame(target: FakeRenderTarget): FrameImage =
    val _ = RendererCursorOverlay.renderWithCursorOverlay(
      state,
      target,
      codeFont,
      textFont,
      uiFont,
      TestMeasure.cellMetrics(uiFont),
      None,
      surfaces = SkiaRasterSurfaceFactory
    )
    target.baseOnly.last

  private def differing(a: FrameImage, b: FrameImage): Int =
    if a.widthPx != b.widthPx || a.heightPx != b.heightPx then Int.MaxValue
    else a.argb.indices.count(index => a.argb(index) != b.argb(index))

  private val cases = List(
    ("its canvas has grown and the grid for it is not yet published", gridFor(smallW, smallH), logicalW, logicalH),
    (
      "its canvas has gone back to the old size while the grid for the new one is published",
      gridFor(logicalW, logicalH),
      smallW,
      smallH
    )
  )

  cases.foreach { (when, grid, widthPx, heightPx) =>
    s"A full frame drawn while $when" should "equal the frame drawn when the two agree, at the size it is drawn at" in {
      val drawn   = fullFrame(target(grid, widthPx, heightPx))
      val settled = fullFrame(target(gridFor(widthPx, heightPx), widthPx, heightPx))
      differing(drawn, settled) shouldBe 0
    }

    s"A frame with its carets drawn while $when" should "equal the frame drawn when the two agree, at the size it is drawn at" in {
      val drawn   = overlaidFrame(target(grid, widthPx, heightPx))
      val settled = overlaidFrame(target(gridFor(widthPx, heightPx), widthPx, heightPx))
      differing(drawn, settled) shouldBe 0
    }
  }
