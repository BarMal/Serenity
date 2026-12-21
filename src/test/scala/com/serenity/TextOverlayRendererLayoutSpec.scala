package com.serenity

import java.awt.Font

import com.serenity.config.{AppConfig, StatusLineColors}
import com.serenity.rope.Balance
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.{
  CellMetrics,
  LayoutRect,
  LogicalPixelRect,
  OverlayRow,
  OverlayRowLayout,
  OverlaySegment,
  ResolvedSurfaceComposition,
  SurfaceIntrinsicSize,
  SurfacePaintBox,
  SurfacePaintKind,
  SurfacePaintLayout
}
import com.serenity.ui.renderer.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TextOverlayRendererLayoutSpec extends AnyFlatSpec with Matchers:

  private val advances = MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())

  private def renderOverlay(
    surface: RenderSurface,
    overlay: TextOverlayView,
    theme: Theme,
    config: AppConfig,
    cursorVisible: Boolean,
    font: Font,
    metrics: CellMetrics
  ): Unit = TextOverlayRenderer.render(
    surface,
    overlay,
    theme,
    config,
    cursorVisible,
    AwtFonts.spec(font),
    metrics,
    advances
  )

  given Balance = Balance.default

  "TextOverlayRenderer" should "highlight selected segments in plain breadcrumb rows" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 50, 5),
      header = Some(
        OverlayRow(
          plainText = "UI Presets > Edit Preset: Writing > Fonts",
          segments = List(
            OverlaySegment("UI Presets >", selected = true),
            OverlaySegment("Edit Preset: Writing >", selected = true),
            OverlaySegment("Fonts")
          )
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(1) should include("UI Presets > Edit Preset: Writing > Fonts")
    surface.getBg(1, 1) shouldBe Theme.light.highlighted.background
    surface.getBg(14, 1) shouldBe Theme.light.highlighted.background
    surface.getBg(38, 1) shouldBe Theme.light.panel.background
  }

  it should "render command runner settings rows with stable label, hint, and value columns" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 70, 6),
      rows = List(
        OverlayRow(
          plainText = "Code Font: Used in code buffers Monaspace Neon",
          selected = true,
          segments = List(
            OverlaySegment("Code Font"),
            OverlaySegment("Used in code buffers"),
            OverlaySegment("Monaspace Neon", selected = true)
          ),
          layout = OverlayRowLayout.Columns
        ),
        OverlayRow(
          plainText = "UI Font: Used in the app interface SansSerif",
          segments = List(
            OverlaySegment("UI Font"),
            OverlaySegment("Used in the app interface"),
            OverlaySegment("SansSerif", selected = true)
          ),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val firstRow  = surface.getRow(1)
    val secondRow = surface.getRow(2)
    firstRow.indexOf("Used") shouldBe secondRow.indexOf("Used")
    firstRow.indexOf("Monaspace") + "Monaspace Neon".length shouldBe
      secondRow.indexOf("SansSerif") + "SansSerif".length
  }

  it should "render content from an explicit overlay content rect when one is provided" in {
    val surface = new MockRenderSurface(20, 8)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 10, 6),
      contentRect = Some(LayoutRect(3, 2, 4, 2)),
      rows = List(OverlayRow(plainText = "ABCD"))
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(2).slice(3, 7) shouldBe "ABCD"
    surface.getRow(1) should not include "ABCD"
    surface.getRow(2).slice(1, 3) shouldBe "  "
  }

  it should "position rows from an explicit overlay content rect via its composition" in {
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 10, 6),
      contentRect = Some(LayoutRect(3, 2, 4, 4)),
      header = Some(OverlayRow("head")),
      rows = List(OverlayRow("A"), OverlayRow("B"), OverlayRow("C")),
      footer = Some(OverlayRow("foot"))
    )

    overlay.composition
      .map(_.paintBoxes.map(box => box.kind -> box.rect.y.toInt))
      .shouldBe(
        Some(
          List(
            SurfacePaintKind.Heading -> 2,
            SurfacePaintKind.Text    -> 3,
            SurfacePaintKind.Text    -> 4,
            SurfacePaintKind.Footer  -> 5
          )
        )
      )
  }

  it should "keep narrow column rows inside their assigned content rect" in {
    val surface = new MockRenderSurface(20, 8)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 12, 5),
      contentRect = Some(LayoutRect(3, 2, 4, 1)),
      rows = List(
        OverlayRow(
          plainText = "Label Hint Value",
          segments = List(OverlaySegment("Label"), OverlaySegment("Hint"), OverlaySegment("Value")),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(2).slice(3, 7) shouldBe "L  V"
    surface.getRow(2).charAt(7) shouldBe ' '
  }

  it should "keep narrow two-column rows inside their assigned content rect" in {
    val surface = new MockRenderSurface(20, 8)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 12, 5),
      contentRect = Some(LayoutRect(3, 2, 3, 1)),
      rows = List(
        OverlayRow(
          plainText = "Label Hint",
          segments = List(OverlaySegment("Label"), OverlaySegment("Hint")),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(2).slice(3, 6) shouldBe "L H"
    surface.getRow(2).charAt(6) shouldBe ' '
  }

  it should "right-align selected command option values in the value column" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 70, 6),
      rows = List(
        OverlayRow(
          plainText = "Animation Style: None, subtle, or full Full",
          selected = true,
          segments = List(
            OverlaySegment("Animation Style"),
            OverlaySegment("None, subtle, or full"),
            OverlaySegment("Full", selected = true)
          ),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val contentWidth = overlay.rect.width - 2
    val valueWidth   = math.min(18, math.max(8, contentWidth / 4))
    val valueEnd     = overlay.rect.x + 1 + contentWidth
    val valueStart   = valueEnd - valueWidth
    val expectedX    = valueStart + valueWidth - "Full".length

    surface.getRow(1).slice(expectedX, expectedX + "Full".length) shouldBe "Full"
  }

  it should "render overlay footers in the footer slot from the shared frame contract" in {
    val surface = new MockRenderSurface(80, 8)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 30, 7),
      header = Some(OverlayRow("header")),
      rows = List(OverlayRow("one item")),
      footer = Some(OverlayRow("1/1"))
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(1) should include("header")
    surface.getRow(2) should include("one item")
    surface.getRow(5) should include("1/1")
    surface.getRow(3) should not include "1/1"
  }

  it should "render a persistent key-hint row above the footer, distinct from both it and the item rows (issue #931, Stage 3)" in {
    val surface = new MockRenderSurface(80, 9)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 30, 8),
      header = Some(OverlayRow("header")),
      rows = List(OverlayRow("one item")),
      keyHintRow = Some(OverlayRow("Esc dismiss")),
      footer = Some(OverlayRow("1/1"))
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getRow(1) should include("header")
    surface.getRow(2) should include("one item")
    surface.getRow(5) should include("Esc dismiss")
    surface.getRow(6) should include("1/1")
    surface.getRow(5) should not include "1/1"
    surface.getRow(6) should not include "Esc dismiss"
  }

  it should "truncate long selected column text from the end instead of dropping the leading characters" in {
    val surface = new MockRenderSurface(40, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 24, 5),
      rows = List(
        OverlayRow(
          plainText = "Extremely Long Setting Name: Helpful hint Value",
          selected = true,
          segments = List(
            OverlaySegment("Extremely Long Setting Name"),
            OverlaySegment("Helpful hint"),
            OverlaySegment("Value", selected = true)
          ),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    val renderedRow = surface.getRow(1)
    renderedRow should include("Extre")
    renderedRow should not include "etting"
  }

  it should "render font preview segments with the segment font family" in {
    val surface = new MockRenderSurface(60, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 50, 5),
      rows = List(
        OverlayRow(
          plainText = "Serif - Used in prose buffers",
          segments = List(
            OverlaySegment("Serif", fontFamily = Some(Font.SERIF)),
            OverlaySegment("Used in prose buffers")
          ),
          layout = OverlayRowLayout.Columns
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = true, font, metrics)

    surface.setFontCalls.map(_.getFamily) should contain(Font.SERIF)
    surface.setFontCalls.last.getFamily shouldBe font.getFamily
  }

  it should "render an inline icon run with its icon font before the label" in {
    val surface        = new MockRenderSurface(40, 6)
    val font           = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics        = TestMeasure.cellMetrics(font)
    val iconFontFamily = FontLoader.toolbarIconFontFamily.getOrElse(fail("Expected bundled toolbar icon font"))
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 30, 5),
      rows = List(
        OverlayRow(
          plainText = "Bold",
          segments = List(
            OverlaySegment(
              "Bold",
              inlineIcon = Some("\ue238"),
              inlineIconFontFamily = Some(iconFontFamily)
            )
          ),
          layout = OverlayRowLayout.Distributed
        )
      )
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.putStringCalls.map(_.s) should contain("\ue238")
    surface.putStringCalls.map(_.s) should contain("Bold")
    surface.setFontCalls.map(_.getFamily) should contain(iconFontFamily)
    surface.setFontCalls.last.getFamily shouldBe font.getFamily
  }

  it should "paint a SurfacePaintLayout.Distributed composition box the same way OverlaySegmentRowRenderer.renderCompactDistributedRow paints an equivalent OverlayRowLayout.Distributed row: per-segment allocated width plus an inter-segment separator glyph owned by neither segment" in {
    val surface = new MockRenderSurface(24, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val segments = List(
      OverlaySegment("Ax", allocatedWidth = Some(3), trailingSeparator = true),
      OverlaySegment("By", allocatedWidth = Some(3))
    )
    val box = SurfacePaintBox(
      kind = SurfacePaintKind.Text,
      rect = LogicalPixelRect(1, 1, 10, 1),
      text = Some("Ax By"),
      segments = segments,
      layout = SurfacePaintLayout.Distributed
    )
    val composition = ResolvedSurfaceComposition(
      bounds = LogicalPixelRect(0, 0, 20, 3),
      intrinsicSize = SurfaceIntrinsicSize(20, 3),
      paintBoxes = List(box),
      hitRegions = Nil,
      focusOrder = Nil
    )
    val overlay = TextOverlayView(rect = LayoutRect(0, 0, 20, 4), composition = Some(composition))

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    val row = surface.getRow(1)
    row.slice(1, 3) shouldBe "Ax"
    row.charAt(4) shouldBe '│'
    row.slice(6, 8) shouldBe "By"
  }

  it should "use theme panel colours for rows without animation overrides" in {
    val surface = new MockRenderSurface(24, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val theme = Theme.light.copy(
      panel = Theme.light.panel.copy(
        foreground = RenderColor.fromRgba(0x12, 0x34, 0x56),
        background = RenderColor.fromRgba(0xab, 0xcd, 0xef)
      )
    )
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 18, 4),
      rows = List(OverlayRow(plainText = "plain row"))
    )

    renderOverlay(surface, overlay, theme, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getFg(1, 1) shouldBe theme.panel.foreground
    surface.getBg(1, 1) shouldBe theme.panel.background
  }

  it should "override the cursor info bar's background alpha when configured" in {
    val surface = new MockRenderSurface(24, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val config  = AppConfig.default.withStatusLineColors(StatusLineColors(backgroundAlpha = Some(0.5)))
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 18, 4),
      rows = List(OverlayRow(plainText = "12:1")),
      surfaceId = Some(com.serenity.state.models.UiSurface.StatusLineSurfaceId)
    )

    renderOverlay(surface, overlay, Theme.light, config, cursorVisible = false, font, metrics)

    val bg = surface.getBg(1, 1)
    bg.red shouldBe Theme.light.panel.background.red
    bg.green shouldBe Theme.light.panel.background.green
    bg.blue shouldBe Theme.light.panel.background.blue
    bg.alpha shouldBe 128
  }

  it should "keep the theme's own panel background alpha for the cursor info bar when no override is configured" in {
    val surface = new MockRenderSurface(24, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 18, 4),
      rows = List(OverlayRow(plainText = "12:1")),
      surfaceId = Some(com.serenity.state.models.UiSurface.StatusLineSurfaceId)
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getBg(1, 1) shouldBe Theme.light.panel.background
  }

  it should "leave every other panel's background alpha unaffected by a cursor-info-bar alpha override" in {
    val surface = new MockRenderSurface(24, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val config  = AppConfig.default.withStatusLineColors(StatusLineColors(backgroundAlpha = Some(0.5)))
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 18, 4),
      rows = List(OverlayRow(plainText = "some panel")),
      surfaceId = Some(com.serenity.state.models.SurfaceId("some-other-surface"))
    )

    renderOverlay(surface, overlay, Theme.light, config, cursorVisible = false, font, metrics)

    surface.getBg(1, 1) shouldBe Theme.light.panel.background
  }

  // #1295: the cursor info bar had no way to override its own theme colours -- only its background alpha (above).
  it should "override the cursor info bar's foreground and background colours when configured" in {
    val surface    = new MockRenderSurface(24, 6)
    val font       = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics    = TestMeasure.cellMetrics(font)
    val foreground = RenderColor.fromRgba(0x11, 0x22, 0x33)
    val background = RenderColor.fromRgba(0x44, 0x55, 0x66)
    val config = AppConfig.default.withStatusLineColors(
      com.serenity.config.StatusLineColors(Some(foreground), Some(background))
    )
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 18, 4),
      rows = List(OverlayRow(plainText = "12:1")),
      surfaceId = Some(com.serenity.state.models.UiSurface.StatusLineSurfaceId)
    )

    renderOverlay(surface, overlay, Theme.light, config, cursorVisible = false, font, metrics)

    surface.getFg(1, 1) shouldBe foreground
    surface.getBg(1, 1) shouldBe background
  }

  it should "keep the theme's own panel colours for the cursor info bar when no colour override is configured" in {
    val surface = new MockRenderSurface(24, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 18, 4),
      rows = List(OverlayRow(plainText = "12:1")),
      surfaceId = Some(com.serenity.state.models.UiSurface.StatusLineSurfaceId)
    )

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    surface.getFg(1, 1) shouldBe Theme.light.panel.foreground
    surface.getBg(1, 1) shouldBe Theme.light.panel.background
  }

  it should "leave every other panel's colours unaffected by a cursor-info-bar colour override" in {
    val surface = new MockRenderSurface(24, 6)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val config = AppConfig.default.withStatusLineColors(
      com.serenity.config
        .StatusLineColors(Some(RenderColor.fromRgba(0x11, 0x22, 0x33)), Some(RenderColor.fromRgba(0x44, 0x55, 0x66)))
    )
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 18, 4),
      rows = List(OverlayRow(plainText = "some panel")),
      surfaceId = Some(com.serenity.state.models.SurfaceId("some-other-surface"))
    )

    renderOverlay(surface, overlay, Theme.light, config, cursorVisible = false, font, metrics)

    surface.getFg(1, 1) shouldBe Theme.light.panel.foreground
    surface.getBg(1, 1) shouldBe Theme.light.panel.background
  }

  it should "paint a TabBarSurfaceComposition's tabs at their allocated columns, with the dirty glyph in an unsaved tab's label and the active tab highlighted (issues #1075/#1076)" in {
    val surface = new MockRenderSurface(24, 4)
    val font    = Font(Font.MONOSPACED, Font.PLAIN, 12)
    val metrics = TestMeasure.cellMetrics(font)
    val entries = List(
      com.serenity.state.models.TabListEntry(com.serenity.state.models.BufferId(0), "one", isDirty = false),
      com.serenity.state.models.TabListEntry(com.serenity.state.models.BufferId(1), "two", isDirty = true)
    )
    // A tab is its label plus a padding cell either side, and the active tab a two-cell close box besides: "one" -> 5,
    // "two ●" active -> 9. Tab 0 is [0,5) and, after the 2-column gap, tab 1 is [7,16).
    val composition = com.serenity.ui.layout.TabBarSurfaceComposition.forTabBar(
      entries,
      activeBufferId = Some(com.serenity.state.models.BufferId(1)),
      rect = LayoutRect(0, 0, 20, 1),
      settings = com.serenity.ui.layout.TabBarSettings(measure =
        com.serenity.ui.layout.TabTitleMeasure.proportional(
          label =>
            if label.isEmpty then 0.0
            else
              java.awt.font
                .TextLayout(label, font, com.serenity.testkit.TestMeasure.awtFontRenderContext)
                .getAdvance
                .toDouble
          ,
          com.serenity.ui.renderer.SurfaceTextInset.px(AppConfig.default),
          metrics.charWidth.toDouble
        )
      )
    )
    val overlay = TextOverlayView(rect = LayoutRect(0, 0, 20, 3), composition = Some(composition))

    renderOverlay(surface, overlay, Theme.light, AppConfig.default, cursorVisible = false, font, metrics)

    // A title starts one padding cell into its tab, wherever the layout put the tab, and the separator is the cell
    // after the first tab.
    val tabs = composition.hitRegions.map(_.rect.x.toInt)
    val row  = surface.getRow(0)
    row.slice(tabs(0) + 1, tabs(0) + 4) shouldBe "one"
    row.charAt(tabs(1) - 2) shouldBe '│'
    row.slice(tabs(1) + 1, tabs(1) + 4) shouldBe "two"
    row.charAt(tabs(1) + 5) shouldBe '●'
    surface.getBg(tabs(0) + 1, 0) shouldBe Theme.light.panel.background
    surface.getBg(tabs(1) + 1, 0) shouldBe Theme.light.highlighted.background
  }
