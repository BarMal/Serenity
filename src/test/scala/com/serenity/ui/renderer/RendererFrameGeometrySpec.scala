package com.serenity.ui.renderer

import com.serenity.PersistedFrameFixture
import com.serenity.state.models.{AppState, CursorPosition}
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Each frame tells its target where its text is painted (#2971), so the input method and a screen reader ask the
  * frame that is on screen, and get the caret the renderer painted.
  */
class RendererFrameGeometrySpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private def target: FakeRenderTarget =
    new FakeRenderTarget(cellMetrics, viewport, logicalW, logicalH, DeviceScale(1.0, 1.0))

  private def frame(state: AppState, into: FakeRenderTarget): Boolean =
    RendererCursorOverlay.renderWithCursorOverlay(
      state,
      into,
      AwtFonts.spec(codeFont),
      AwtFonts.spec(textFont),
      AwtFonts.spec(uiFont),
      TestMeasure.cellMetrics(uiFont),
      None,
      surfaces = SkiaRasterSurfaceFactory
    )

  "A frame" should "tell its target where it painted the caret" in {
    val into = target
    frame(stateOf("hello\nworld", CursorPosition(1, 3), dirty = false), into) shouldBe true

    val painted = into.overlayCarets.lastOption.flatMap(_.headOption).map(_.rect)
    painted should not be empty
    into.frameGeometries.lastOption.flatMap(_.caret) shouldBe painted
  }

  "A caret-only redraw" should "tell its target where the caret moved to" in {
    val into = target
    frame(stateOf("hello\nworld", CursorPosition(0, 1), dirty = false), into) shouldBe true
    val moved = stateOf("hello\nworld", CursorPosition(1, 4), dirty = false)

    RendererCursorOverlay.renderCursorOnly(
      moved,
      cursorVisible = true,
      into,
      AwtFonts.spec(codeFont),
      AwtFonts.spec(textFont),
      AwtFonts.spec(uiFont),
      TestMeasure.cellMetrics(uiFont),
      None
    ) shouldBe true

    val painted = into.overlayCarets.lastOption.flatMap(_.headOption).map(_.rect)
    painted should not be empty
    into.frameGeometries.lastOption.flatMap(_.caret) shouldBe painted
  }
