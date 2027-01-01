package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a measured row's caret and its bold text end. Its segments are drawn one after another in the interface font,
  * so the caret follows all the text before it, not the cell its segment would start on; and a bold heading is measured
  * in the bold face it is drawn in, so the box clipping it holds its last letter.
  */
class MeasuredRowEdgesSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFontSpecs.logical("SansSerif", 12f)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val advances = TestMeasure.renderCaches().measuredAdvances

  "The caret in a measured row of segments" should "follow all the text before it, the earlier segments included" in {
    val header = OverlayRow(
      plainText = "Settings search: corner",
      cursorColumn = Some(23),
      segments = List(OverlaySegment("Settings search:"), OverlaySegment("corner"))
    )

    OverlayRowCaret.placement(header, 0, 60, 23, useMeasuredCursor = true).map(p => (p.x, p.textBeforeCursor)) shouldBe
      Some((0, "Settings search: corner"))
  }

  "A bold heading" should "be clipped no narrower than its text in the bold face" in {
    val heading = SurfacePaintBox(
      SurfacePaintKind.Heading,
      LogicalPixelRect(0, 0, 40, 1),
      text = Some("Settings"),
      tone = OverlayTone.Muted,
      bold = true
    )
    val surface = new MockRenderSurface(40, 2, measuresText = true)
    TextOverlayRenderer.render(
      surface,
      TextOverlayView(
        LayoutRect(0, 0, 40, 2),
        borderCells = 0,
        composition = Some(
          ResolvedSurfaceComposition(
            LogicalPixelRect(0, 0, 40, 2),
            SurfaceIntrinsicSize(40, 2),
            List(heading),
            Nil,
            Nil
          )
        )
      ),
      Theme.dark,
      AppConfig.default,
      cursorVisible = false,
      font,
      metrics,
      advances
    )
    val boldPx = advances.advanceOf("Settings", font.copy(bold = true))
    assume(boldPx > advances.advanceOf("Settings", font), "the test font's bold face is no wider than its regular one")

    surface.pixelClipCalls.map(_.widthPx).maxOption.getOrElse(fail("no clip")).toDouble should be >= boldPx.toDouble
  }
