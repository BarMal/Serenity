package com.serenity

import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.{ConfirmPrompt, Modal}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{
  CellMetrics,
  LayoutRect,
  LogicalPixelRect,
  ModalSurfaceComposition,
  OverlayRow,
  OverlayRowLayout,
  OverlaySegment,
  OverlayTone,
  ResolvedSurfaceComposition,
  SurfaceFrameLayout,
  SurfaceIntrinsicSize,
  SurfacePaintBox,
  SurfacePaintKind
}
import com.serenity.ui.renderer.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TextOverlayRendererInteractionSpec extends AnyFlatSpec with Matchers:

  private val advances = MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())

  private def renderOverlay(
    surface: RenderSurface,
    overlay: TextOverlayView,
    theme: Theme,
    config: AppConfig,
    cursorVisible: Boolean,
    font: FontSpec,
    metrics: CellMetrics
  ): Unit = TextOverlayRenderer.render(
    surface,
    overlay,
    theme,
    config,
    cursorVisible,
    font,
    metrics,
    advances
  )

  given Balance = Balance.default

  private def closePrompt(frame: LayoutRect, highlighted: Int = 0): Option[ResolvedSurfaceComposition] =
    val prompt = ConfirmPrompt.closeUnsaved("notes.scala")
    val modal  = Modal.Confirm(prompt.copy(choices = prompt.choices.select(highlighted, prompt.choices.items.size)))
    ModalSurfaceComposition.forModal(modal, frame, targetRows = 2)

  "TextOverlayRenderer" should "paint close prompt controls from shared composition boxes" in {
    val surface = new MockRenderSurface(50, 14)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val frame = LayoutRect(
      2,
      1,
      40,
      ModalSurfaceComposition.frameHeight(
        Modal.Confirm(ConfirmPrompt.closeUnsaved("notes.scala")),
        targetRows = 2,
        width = 72
      )
    )
    val overlay = TextOverlayView(
      rect = frame,
      contentRect = Some(SurfaceFrameLayout(frame).contentRect),
      composition = closePrompt(frame, highlighted = 1)
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(frame.y + 1) should include("unsaved changes")
    surface.getRow(frame.y + 2) should include("notes.scala")
    surface.getRow(frame.y + 5) should include("Close Anyway")
    surface.getBg(frame.x + 1, frame.y + 5) shouldBe Theme.light.highlighted.background
  }

  it should "paint a box's tone as its foreground, unless the box is selected" in {
    val surface = new MockRenderSurface(30, 8)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = com.serenity.testkit.TestMeasure.cellMetrics(font)
    val frame   = LayoutRect(0, 0, 20, 6)
    val bounds  = LogicalPixelRect(1, 1, 18, 4)
    def box(text: String, row: Int, tone: OverlayTone, selected: Boolean = false) =
      SurfacePaintBox(
        SurfacePaintKind.ActionItem,
        bounds.copy(y = 1.0 + row, height = 1),
        Some(text),
        selected = selected,
        tone = tone
      )
    val composition = ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = List(
        box("Danger", 0, OverlayTone.Error),
        box("Primary", 1, OverlayTone.Accent),
        box("Picked", 2, OverlayTone.Error, selected = true),
        box("Plain", 3, OverlayTone.Normal)
      ),
      hitRegions = Nil,
      focusOrder = Nil
    )
    val theme                        = Theme.light
    val overlay                      = TextOverlayView(rect = frame, composition = Some(composition))
    def rgb(color: RenderColor): Int = color.argb & 0xffffff

    renderOverlay(surface, overlay, theme, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(1).slice(1, 7) shouldBe "Danger"
    rgb(surface.getFg(1, 1)) shouldBe rgb(theme.error.foreground)
    rgb(surface.getFg(1, 2)) shouldBe rgb(theme.accent)
    rgb(surface.getFg(1, 3)) shouldBe rgb(theme.highlighted.foreground)
    rgb(surface.getBg(1, 3)) shouldBe rgb(theme.highlighted.background)
    rgb(surface.getFg(1, 4)) shouldBe rgb(theme.panel.foreground)
  }

  it should "keep reflowed close prompt controls inside a constrained frame" in {
    val surface = new MockRenderSurface(40, 8)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val frame   = LayoutRect(2, 2, 30, 4)
    val overlay = TextOverlayView(
      rect = frame,
      contentRect = Some(SurfaceFrameLayout(frame).contentRect),
      composition = closePrompt(frame)
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(frame.bottom).trim shouldBe empty
    (frame.x until frame.right).exists(x => surface.getRow(frame.bottom - 2).charAt(x) != ' ') shouldBe true
  }

  it should "render close workflow action choices when the frame reserves enough content rows" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 50, 5),
      header = Some(OverlayRow("unsaved changes")),
      rows = List(
        OverlayRow("Buffer 0 - unsaved"),
        OverlayRow(
          plainText = "Save Close Anyway Cancel",
          segments = List(
            OverlaySegment("Save", selected = true),
            OverlaySegment("Close Anyway"),
            OverlaySegment("Cancel")
          ),
          layout = OverlayRowLayout.Distributed
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(1) should include("unsaved changes")
    surface.getRow(2) should include("Buffer 0 - unsaved")
    surface.getRow(3) should include("Close Anyway")
  }

  it should "position a fractional cursor gap at its logical-pixel origin" in {
    val surface = new MockRenderSurface(20, 8)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = CellMetrics(charWidth = 8, lineHeight = 20, ascent = 15)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 1, 10, 3),
      rows = List(OverlayRow("row")),
      verticalOffsetRows = 0.5
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.pixelTranslationCalls.map(_.yPx) should contain(10.0)
  }

  it should "use fractional logical-pixel row positions for every overlay row layout" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = CellMetrics(charWidth = 8, lineHeight = 20, ascent = 15)
    val layouts = List(
      OverlayRow("plain", layout = OverlayRowLayout.Plain),
      OverlayRow(
        "columns",
        segments = List(OverlaySegment("columns"), OverlaySegment("hint")),
        layout = OverlayRowLayout.Columns
      ),
      OverlayRow(
        "split",
        segments = List(OverlaySegment("split"), OverlaySegment("value")),
        layout = OverlayRowLayout.Split
      ),
      OverlayRow(
        "distributed",
        segments = List(OverlaySegment("left"), OverlaySegment("right")),
        layout = OverlayRowLayout.Distributed
      )
    )
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 40, 8),
      rows = layouts,
      itemGapRows = 0.25
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.putStringPixelYCalls.filter(_.text.nonEmpty).map(_.pixelY).distinct should contain allOf (20, 45, 70, 95)
  }

  "TextOverlayRenderer" should "scroll a long editable split row horizontally to keep the caret visible" in {
    val surface = new MockRenderSurface(20, 8)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val rowText = "Editor Font Size: 1234567890"
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 12, 5),
      rows = List(
        OverlayRow(
          plainText = rowText,
          selected = true,
          cursorColumn = Some(rowText.length),
          segments = List(
            OverlaySegment("Editor Font Size"),
            OverlaySegment("1234567890", selected = true)
          ),
          layout = OverlayRowLayout.Split
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    surface.drawRunPxCalls.map(run => (run.s, run.xPx)) shouldBe List((" 1234567890", metrics.toPixelX(1).toFloat))
    surface.fillPixelRectCalls should not be empty
    surface.fillPixelRectCalls.last.xPx should be >= metrics.toPixelX(1)
  }

  it should "place an editable split row caret after the inline value segment" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = TestFontSpecs.logical("SansSerif", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val query   = "iiiiWWWW"
    val rowText = s"Find $query"
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 40, 5),
      rows = List(
        OverlayRow(
          plainText = rowText,
          selected = true,
          cursorColumn = Some(rowText.length),
          segments = List(
            OverlaySegment("Find"),
            OverlaySegment(query, selected = true)
          ),
          layout = OverlayRowLayout.Split
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    surface.getRow(1).slice(1, 1 + rowText.length) shouldBe rowText

    val valueX = 1 + "Find ".length
    val caretXs =
      com.serenity.ui.layout.TextLayoutSnapshot.caretXsForText(query, font.copy(bold = true), TestMeasure.layoutMemos())
    val expectedCursorX = metrics.toPixelX(valueX) + math.round(caretXs.last)

    surface.fillPixelRectCalls.last.xPx shouldBe expectedCursorX
  }

  it should "paint a plain editable row caret using the cursor colour" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = TestFontSpecs.logical("SansSerif", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val rowText = "search: iiiiWWWW"
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 40, 5),
      rows = List(
        OverlayRow(
          plainText = rowText,
          cursorColumn = Some(rowText.length)
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    surface.fillPixelRectCalls.last.color shouldBe Theme.light.cursor
    surface.fillPixelRectCalls.last.yPx shouldBe metrics.toPixelY(1)
  }

  it should "place a plain editable row caret at the measured text end for proportional fonts" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = TestFontSpecs.logical("SansSerif", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val rowText = "search: iiiiWWWW"
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 40, 5),
      rows = List(
        OverlayRow(
          plainText = rowText,
          cursorColumn = Some(rowText.length)
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val caretXs =
      com.serenity.ui.layout.TextLayoutSnapshot
        .caretXsForText(rowText, font, TestMeasure.layoutMemos())
    val expectedCursorX = metrics.toPixelX(1) + math.round(caretXs.last)

    surface.fillPixelRectCalls.last.xPx shouldBe expectedCursorX
  }

  it should "render editable plain row text and caret with the same measured baseline" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = TestFontSpecs.logical("SansSerif", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val rowText = "search: iiiiWWWW"
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 40, 5),
      rows = List(
        OverlayRow(
          plainText = rowText,
          cursorColumn = Some(rowText.length)
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val textRun = surface.drawRunPxCalls.find(_.s == rowText).getOrElse(fail("expected measured row text"))
    textRun.yPx shouldBe metrics.toPixelY(1)
    textRun.lineHeightPx shouldBe metrics.lineHeight
    textRun.ascentPx shouldBe metrics.ascent
    surface.fillPixelRectCalls.last.yPx shouldBe textRun.yPx
    surface.fillPixelRectCalls.last.heightPx shouldBe textRun.lineHeightPx
  }

  it should "keep measured row text and caret pixel writes inside the content rect" in {
    val surface = new MockRenderSurface(30, 8)
    val font    = TestFontSpecs.logical("SansSerif", 18f)
    val metrics = TestMeasure.cellMetrics(font)
    val rowText = "WWWWWWWWWWWW"
    val overlay = TextOverlayView(
      rect = LayoutRect(3, 1, 8, 5),
      rows = List(
        OverlayRow(
          plainText = rowText,
          cursorColumn = Some(rowText.length)
        )
      )
    )
    val contentRect = com.serenity.ui.layout.SurfaceFrameLayout(overlay.rect).contentRect
    val leftPx      = metrics.toPixelX(contentRect.x)
    val rightPx     = metrics.toPixelX(contentRect.right)

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val textRun = surface.drawRunPxCalls.find(_.s.nonEmpty).getOrElse(fail("expected measured row text"))
    textRun.xPx should be >= leftPx.toFloat
    textRun.xPx + textRun.bgWidthPx should be <= rightPx.toFloat

    val cursor = surface.fillPixelRectCalls.filter(_.color == Theme.light.cursor).last
    cursor.xPx should be >= leftPx
    cursor.xPx + cursor.widthPx should be <= rightPx
    cursor.yPx should be >= metrics.toPixelY(contentRect.y)
    cursor.yPx + cursor.heightPx should be <= metrics.toPixelY(contentRect.bottom)
  }

  it should "keep editable command setting columns anchored when the value overflows" in {
    val surface = new MockRenderSurface(40, 6)
    val font    = TestFontSpecs.logical("Monospaced", 12f)
    val metrics = TestMeasure.cellMetrics(font)
    val rowText = "Line Number Margin: Scale (0.0-4.0) 12345678901234567890"
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 24, 5),
      rows = List(
        OverlayRow(
          plainText = rowText,
          selected = true,
          cursorColumn = Some(rowText.length),
          segments = List(
            OverlaySegment("Line Number Margin"),
            OverlaySegment("Scale (0.0-4.0)"),
            OverlaySegment("12345678901234567890", selected = true)
          ),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val renderedRow = surface.getRow(1)
    renderedRow should include("Line")
    renderedRow should not include "78901234567890"
  }

  it should "place an editable command setting caret on the rendered value cell" in {
    val surface  = new MockRenderSurface(80, 8)
    val gridFont = TestFontSpecs.logical("Monospaced", 12f)
    val font     = TestFontSpecs.logical("SansSerif", 12f)
    val metrics  = TestMeasure.cellMetrics(gridFont)
    val value    = "250"
    val rowText  = s"Animation Duration: Duration in ms $value"
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 70, 6),
      rows = List(
        OverlayRow(
          plainText = rowText,
          selected = true,
          cursorColumn = Some(rowText.length),
          segments = List(
            OverlaySegment("Animation Duration"),
            OverlaySegment("Duration in ms"),
            OverlaySegment(value, selected = true)
          ),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    surface.setFont(font)
    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val contentWidth = overlay.rect.width - 2
    val labelWidth   = math.min(22, math.max(8, contentWidth / 3))
    val valueWidth   = math.min(18, math.max(8, contentWidth / 4))
    val hintWidth    = math.max(0, contentWidth - labelWidth - valueWidth - 2)
    val valueCellX   = overlay.rect.x + 1 + labelWidth + hintWidth + 2
    val valueX       = valueCellX + valueWidth - value.length

    surface.getRow(1).slice(valueX, valueX + value.length) shouldBe value
    val caretXs =
      com.serenity.ui.layout.TextLayoutSnapshot.caretXsForText(value, font, TestMeasure.layoutMemos())
    val rawCaretXPx     = metrics.toPixelX(valueX) + math.round(caretXs.last)
    val contentRightXPx = metrics.toPixelX(com.serenity.ui.layout.SurfaceFrameLayout(overlay.rect).contentRect.right)
    val caret           = surface.fillPixelRectCalls.last
    caret.xPx shouldBe math.min(rawCaretXPx, contentRightXPx - caret.widthPx)
    caret.xPx + caret.widthPx should be <= contentRightXPx
  }
