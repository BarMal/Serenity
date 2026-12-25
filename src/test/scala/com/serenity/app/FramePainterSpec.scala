package com.serenity.app

import cats.effect.unsafe.implicits.global
import com.serenity.PersistedFrameFixture
import com.serenity.state.models.{AppState, CursorPosition, Damage}
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FakeRenderTarget, ScreenIdentity, SurfaceGeometry, SurfaceView}
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A window's frames are painted through a [[FramePainter]], and what a frame is sized and cached against is a
  * [[SurfaceView]]: neither names a window system, so a window that is not a Swing canvas can supply both.
  */
class FramePainterSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val state: AppState = stateOf("hello\nworld", CursorPosition(0, 2), dirty = false)

  private val display =
    RuntimeDisplayState.Snapshot(
      AwtFonts.spec(codeFont),
      AwtFonts.spec(textFont),
      AwtFonts.spec(uiFont),
      cellMetrics,
      cellMetrics,
      cellMetrics
    )

  private def target = new FakeRenderTarget(cellMetrics, viewport, logicalW, logicalH, DeviceScale(1.0, 1.0))

  private def paintFull(painter: FramePainter, cursorVisible: Boolean): Unit =
    painter.paintFull(
      state,
      cursorVisible,
      None,
      display,
      Damage.Everything,
      TestMeasure.renderCaches()
    )

  private def paintCursor(painter: FramePainter, cursorVisible: Boolean): Unit =
    painter.paintCursor(
      state,
      cursorVisible,
      None,
      display,
      Damage.Everything,
      TestMeasure.renderCaches()
    )

  "TargetFramePainter.paintFull" should "publish one whole frame, with no carets, when the cursor is hidden" in {
    val fake = target
    paintFull(TargetFramePainter(fake, SkiaRasterSurfaceFactory), cursorVisible = false)

    fake.published should have size 1
    fake.overlayCarets shouldBe empty
  }

  it should "publish the base frame and then the carets over it when the cursor is visible" in {
    val fake = target
    paintFull(TargetFramePainter(fake, SkiaRasterSurfaceFactory), cursorVisible = true)

    fake.baseOnly should have size 1
    fake.overlayCarets should have size 1
  }

  "TargetFramePainter.paintCursor" should "fall back to a whole frame while the target holds no base frame" in {
    val fake = target
    paintCursor(TargetFramePainter(fake, SkiaRasterSurfaceFactory), cursorVisible = true)

    fake.published should have size 1
  }

  it should "publish carets only once the target holds a base frame" in {
    val fake    = target
    val painter = TargetFramePainter(fake, SkiaRasterSurfaceFactory)
    paintFull(painter, cursorVisible = true)
    val publishedBefore = fake.published.size
    paintCursor(painter, cursorVisible = true)

    fake.published should have size publishedBefore
    fake.overlayCarets should have size 2
  }

  "A SurfaceView" should "be all the startup warm-up needs of a window, with no render target behind it" in {
    val view = new SurfaceView:
      def metrics: CellMetrics       = cellMetrics
      def viewportSize: ViewportSize = viewport
      def geometry: SurfaceGeometry =
        SurfaceGeometry(logicalW, logicalH, DeviceScale(1.0, 1.0), ScreenIdentity(new Object))

    OffscreenWarmUpFrames
      .forTarget(view, () => viewport, () => display)
      .use(frames => frames.full(state, Damage.Everything, TestMeasure.renderCaches()))
      .unsafeRunSync()
  }

  "A FakeRenderTarget" should "be usable as a SurfaceView" in {
    val view: SurfaceView = target
    view.geometry.logicalWidthPx shouldBe logicalW
  }

end FramePainterSpec
