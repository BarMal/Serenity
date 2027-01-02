package com.serenity.ui.renderer

import com.serenity.config.AppConfig
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{FramePixels, SkiaFrames}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Wide characters in a field's text stand as close together as the font sets them, which is where the caret and an
  * input method's text are measured to be (#2349), and not two cells apart.
  */
class WideTextInFieldsSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFontSpecs.logical("SansSerif", 12f)
  private val metrics  = CellMetrics(charWidth = 9, lineHeight = 16, ascent = 12)
  private val advances = MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())
  private val theme    = Theme.light
  private val columns  = 60
  private val width    = columns * metrics.charWidth
  private val rows     = 3
  private val height   = rows * metrics.lineHeight
  private val typed    = "かなkana"

  private def frame(draw: RenderSurface => Unit): FramePixels =
    val image = SkiaFrames.newFrame(width, height)
    val surface = SkiaFrames.surfaceOver(
      image,
      metrics,
      font,
      width,
      height,
      1.0,
      persists = false,
      TestMeasure.renderCaches()
    )
    surface.clearViewport(theme.panel.background)
    draw(surface)
    image

  private def field(layout: SurfacePaintLayout, plainText: String, segments: List[OverlaySegment]): FramePixels =
    val rect = LogicalPixelRect(0, 0, columns, rows)
    val box = SurfacePaintBox(
      SurfacePaintKind.TextInput,
      LogicalPixelRect(0, 1, columns, 1),
      text = Some(plainText),
      cursorOffset = Some(plainText.length),
      segments = segments,
      layout = layout
    )
    frame(surface =>
      TextOverlayRenderer.render(
        surface,
        TextOverlayView(
          LayoutRect(0, 0, columns, rows),
          borderCells = 0,
          composition = Some(ResolvedSurfaceComposition(rect, SurfaceIntrinsicSize(columns, rows), List(box), Nil, Nil))
        ),
        theme,
        AppConfig.default,
        cursorVisible = false,
        font,
        metrics,
        advances
      )
    )

  /** `typed` drawn as one measured run from cell `cell`, as the caret and the pre-edit measure it. */
  private def measured(cell: Int): FramePixels =
    frame { surface =>
      surface.setForegroundColor(theme.panel.foreground)
      surface.setBackgroundColor(theme.panel.background)
      surface.text.drawRunPx(
        metrics.toPixelX(cell).toFloat,
        metrics.lineHeight,
        advances.advanceOf(typed, font),
        metrics.lineHeight,
        advances.rows.baselinePx(font, metrics.lineHeight, metrics.ascent),
        typed
      )
    }

  /** The inked pixels of the field's row, the middle one, clear of the panel's rounded corners. */
  private def inkFrom(cell: Int, image: FramePixels): Vector[(Int, Int)] =
    (for
      y <- metrics.lineHeight until 2 * metrics.lineHeight
      x <- metrics.toPixelX(cell) until width
      if image.rgbAt(x, y) != theme.panel.background.argb
    yield (x, y)).toVector

  /** The panel insets its text by a few pixels, so the shapes are compared from their first inked column. */
  private def agree(cell: Int, shown: FramePixels) =
    def shape(image: FramePixels) =
      val ink  = inkFrom(cell, image)
      val left = ink.map(_._1).minOption.getOrElse(fail("nothing was drawn"))
      ink.map((x, y) => (x - left, y))
    shape(shown) shouldBe shape(measured(cell))

  "A labelled field" should "set wide characters where its caret measures them" in {
    val shown = field(SurfacePaintLayout.Split, s"Find $typed", List(OverlaySegment("Find"), OverlaySegment(typed)))
    agree("Find ".length, shown)
  }

  "A field with no label" should "set wide characters where its caret measures them" in
    agree(0, field(SurfacePaintLayout.Plain, typed, Nil))

  "A setting's value" should "set wide characters where its caret measures them" in {
    val segments            = List("Name", "text", typed, " ").map(OverlaySegment(_))
    val (label, hint, _, _) = OverlayColumnRowRenderer.fourColumnWidths(columns)
    agree(label + hint + 2, field(SurfacePaintLayout.Columns, s"Name text $typed  ", segments))
  }
