package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A box marked bold -- a picker's section heading -- is drawn in bold, and only it. */
class BoldBoxSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFontSpecs.logical("Monospaced", 12f)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val advances = TestMeasure.renderCaches().measuredAdvances

  private def drawn(boxes: List[SurfacePaintBox]): MockRenderSurface =
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    val bounds  = LogicalPixelRect(0, 0, 40, 6)
    TextOverlayRenderer.render(
      surface,
      TextOverlayView(
        LayoutRect(0, 0, 40, 6),
        borderCells = 0,
        composition = Some(ResolvedSurfaceComposition(bounds, SurfaceIntrinsicSize(40, 6), boxes, Nil, Nil))
      ),
      Theme.dark,
      AppConfig.default,
      cursorVisible = false,
      font,
      metrics,
      advances
    )
    surface

  "A bold box" should "be drawn in bold, the box beside it not" in {
    val heading = SurfacePaintBox(
      SurfacePaintKind.Heading,
      LogicalPixelRect(0, 1, 40, 1),
      text = Some("File"),
      tone = OverlayTone.Muted,
      bold = true
    )
    val row     = SurfacePaintBox(SurfacePaintKind.Text, LogicalPixelRect(0, 2, 40, 1), text = Some("Save"))
    val surface = drawn(List(heading, row))

    surface.styledPutStringCalls.filter(_.s.trim == "File").map(_.style.isBold).distinct shouldBe List(true)
    surface.styledPutStringCalls.filter(_.s.trim == "Save").map(_.style.isBold).distinct shouldBe List(false)
  }
