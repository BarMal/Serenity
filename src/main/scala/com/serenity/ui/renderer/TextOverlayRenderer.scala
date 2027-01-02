package com.serenity.ui.renderer

import scala.util.chaining.*

import com.serenity.config.AppConfig
import com.serenity.state.models.UiSurface
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}

object TextOverlayRenderer:

  def render(
    surface: RenderSurface,
    overlay: TextOverlayView,
    theme: Theme,
    config: AppConfig,
    cursorVisible: Boolean,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    window: ViewportSize = CornerRounding.UnboundedWindow,
    keptEdges: Option[KeptEdges] = None
  ): Unit =
    val offsetPx = FloatingSurfaceGeometry.signedRowOffsetPixels(overlay.verticalOffsetRows, cellMetrics)
    surface.pixels.withPixelTranslation(0.0, offsetPx) {
      renderAtLogicalPixelOrigin(
        surface,
        overlay,
        theme,
        config,
        cursorVisible,
        font,
        cellMetrics,
        advances,
        window,
        keptEdges
      )
    }

  /** Where the overlay's caret is on the window, in logical pixels: the last one, as typing goes to the innermost field
    * ([[PreeditInFields]]).
    */
  def caretOf(
    overlay: TextOverlayView,
    config: AppConfig,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    measuresText: Boolean
  ): Option[PixelRect] =
    // A grid of cells draws no part of a cell, so it leaves both out.
    val textInsetPx = if measuresText then SurfaceTextInset.px(config) else 0.0
    val offsetPx =
      if measuresText then FloatingSurfaceGeometry.signedRowOffsetPixels(overlay.verticalOffsetRows, cellMetrics)
      else 0.0
    for
      composition <- overlay.composition
      box         <- composition.paintBoxes.flatMap(LabelledField.drawnAs).findLast(_.cursorOffset.isDefined)
      text        <- box.text
      caret <- OverlayRowPainter.caretOf(
        overlayRowFor(box, text, highlightRadiusPx = 0, textInsetPx),
        math.round(box.rect.x).toInt,
        math.round(box.rect.y * cellMetrics.lineHeight).toInt,
        math.round(box.rect.width).toInt,
        font,
        cellMetrics,
        advances,
        measuresText,
        heightPx = Some(math.round(math.max(1.0, box.rect.height) * cellMetrics.lineHeight).toInt)
      )
    yield caret.copy(
      xPx = caret.xPx + math.round(textInsetPx).toInt,
      yPx = caret.yPx + math.round(offsetPx).toInt
    )

  private def renderAtLogicalPixelOrigin(
    surface: RenderSurface,
    overlay: TextOverlayView,
    theme: Theme,
    config: AppConfig,
    cursorVisible: Boolean,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    window: ViewportSize,
    keptEdges: Option[KeptEdges]
  ): Unit =
    val rect = overlay.rect

    val isStatusLine = overlay.surfaceId.contains(UiSurface.StatusLineSurfaceId)
    // The menu bar is chrome of the same quiet kind as the tab strip, and shares its corners.
    val isTabStrip =
      overlay.surfaceId.contains(UiSurface.TabBarSurfaceId) || overlay.surfaceId.contains(UiSurface.MenuBarSurfaceId)
    val isQuietLine = isStatusLine || isTabStrip
    val element =
      if isStatusLine then ChromeElement.StatusBar
      else if isTabStrip then ChromeElement.TabStrip
      else ChromeElement.FloatingSurface
    val corners = CornerRounding.corners(element, rect, window, config.dockedCornerStyle, config.paneHeaderCorners)

    // Scoped to the one surface the status line's colour overrides name -- every other floating panel keeps painting
    // with the theme's panel colours and alpha exactly as before, unmodified (#1295).
    val statusColors = config.statusLine.colors
    val statusBackgroundAlphaOverride: Option[Int] =
      Option
        .when(isStatusLine)(statusColors.backgroundAlpha)
        .flatten
        .map(alpha => math.round(alpha * 255.0).toInt.max(0).min(255))
    val statusForegroundOverride: Option[RenderColor] =
      Option.when(isStatusLine)(statusColors.foreground).flatten
    val statusBackgroundOverride: Option[RenderColor] =
      Option.when(isStatusLine)(statusColors.background).flatten

    val fg = statusForegroundOverride.getOrElse(theme.panel.foreground)
    val bg = overlay.noticeLevel
      .map(NoticeTinting.background(theme, _, config.surfaceConfig.noticeTint))
      .orElse(statusBackgroundOverride)
      .getOrElse(theme.panel.background)
      .pipe(color => statusBackgroundAlphaOverride.fold(color)(color.withAlpha))

    surface.effects.foreach(_.setAlpha(overlay.alphaMultiplier))

    // A shape clip sends every cell painted through it down a slow path (measured on the former AWT renderer), which the status line and the tab strip
    // cannot afford: they are painted in every frame that changes them. They take their rounded corners from one hard
    // edged fill and are clipped to a rectangle; the tab strip's layout keeps everything it paints clear of the arcs.
    // A floating panel is painted rarely, and keeps the exact shape clip.
    val radiusPx   = config.scaledUiCornerRadiusPx
    val shapedFill = isQuietLine && corners.any && radiusPx > 0
    val framePx    = overlay.framePx(cellMetrics)
    withOptionalRoundRectClip(
      surface,
      rect,
      keptEdges.map(_.inside).orElse(framePx),
      if shapedFill || keptEdges.isDefined then RoundedCorners.None else corners,
      radiusPx
    ) {
      surface.setForegroundColor(fg)
      surface.setBackgroundColor(bg)
      val filled = shapedFill && surface.panelOutlines.exists(
        _.fillRoundRect(rect.x, rect.y, rect.width, rect.height, corners, radiusPx, bg)
      )
      def fill(area: PixelRect): Unit =
        surface.pixels.fillPixelRect(area.xPx, area.yPx, area.widthPx, area.heightPx, bg)
      keptEdges.map(_.filled).orElse(framePx.map(List(_))) match
        case Some(areas) => areas.foreach(fill)
        case None if !filled =>
          for y <- rect.y until rect.bottom do surface.putString(rect.x, y, " " * rect.width)
        case None => ()
      overlay.noticeLevel
        .filter(_ => config.surfaceConfig.noticeAccentBar)
        .foreach(level => drawAccentBar(surface, rect, NoticeTinting.hue(theme, level), cellMetrics))

      val textInsetPx = SurfaceTextInset.px(config)
      // `composition` is `overlay`'s only content representation (issue #1683) -- a surface with genuinely nothing to
      // paint (no bespoke composition and no rows/header/footer/key-hint given at construction) simply has none, and
      // there is no separate plain-rows path left to fall back to.
      overlay.composition.foreach(
        drawComposition(
          surface,
          _,
          theme,
          cursorVisible,
          fg,
          bg,
          font,
          cellMetrics,
          advances,
          textInsetPx,
          highlightRadiusPx = if isTabStrip then config.scaledUiCornerRadiusPx else 0
        )
      )
      if config.surfaceConfig.contextMenuDividers then
        overlay.composition.foreach(drawDividers(surface, _, theme, cellMetrics))
    }
    // The status row and the tab strip are both quiet single lines, not floating panels: no border.
    if !isQuietLine && keptEdges.isEmpty then drawBorder(surface, overlay, framePx, theme, config, corners)

    surface.effects.foreach(_.setAlpha(1.0f))
    surface.setForegroundColor(theme.foreground)
    surface.setBackgroundColor(theme.background)

  /** A bar in the level's colour down the strip's left edge: pixels on a pixel surface, a cell of that colour on a
    * grid.
    */
  private def drawAccentBar(
    surface: RenderSurface,
    rect: LayoutRect,
    hue: RenderColor,
    cellMetrics: CellMetrics
  ): Unit =
    if surface.addressesPixels then
      surface.pixels.fillPixelRect(
        cellMetrics.toPixelX(rect.x),
        cellMetrics.toPixelY(rect.y),
        math.max(4, cellMetrics.charWidth / 2),
        rect.height * cellMetrics.lineHeight,
        hue
      )
    else
      surface.setBackgroundColor(hue)
      for y <- rect.y until rect.bottom do surface.putString(rect.x, y, " ")

  /** The lines between a menu's groups. A cell grid has nothing thinner than a row to draw one with, so it has none. */
  private def drawDividers(
    surface: RenderSurface,
    composition: ResolvedSurfaceComposition,
    theme: Theme,
    cellMetrics: CellMetrics
  ): Unit =
    if surface.addressesPixels then
      composition.paintBoxes.filter(_.dividerAbove).foreach { box =>
        surface.pixels.fillPixelRect(
          math.round(box.rect.x * cellMetrics.charWidth).toInt,
          math.round(box.rect.y * cellMetrics.lineHeight).toInt,
          math.round(box.rect.width * cellMetrics.charWidth).toInt,
          1,
          theme.border
        )
      }

  private def drawBorder(
    surface: RenderSurface,
    overlay: TextOverlayView,
    framePx: Option[PixelRect],
    theme: Theme,
    config: AppConfig,
    corners: RoundedCorners
  ): Unit =
    val rect = overlay.rect
    // A surface with no reserved border cell has content running to its edge, which a frame would draw over. The tab
    // bar is kept out by its caller instead: it paints edge to edge although `borderCellsFor` gives its content kind
    // the default border.
    if overlay.borderCells > 0 && rect.width >= 2 && rect.height >= 2 then
      val (radiusPx, thicknessPx) = (config.scaledUiCornerRadiusPx, config.scaledUiOutlineThicknessPx)
      surface.panelOutlines.foreach { outlines =>
        framePx match
          case Some(frame) => outlines.strokeRoundPixelRect(frame, corners, radiusPx, theme.border, thicknessPx)
          case None =>
            outlines
              .strokeRoundRect(rect.x, rect.y, rect.width, rect.height, corners, radiusPx, theme.border, thicknessPx)
      }

  /** Falls back to running `render` unclipped when the surface can't clip -- content still draws. A rounded clip shapes
    * the fill like the outline, so no square corner shows outside an arc; with nothing to round it is the plain
    * rectangle clip the overlay has always had, which keeps text shifted by the inset from spilling past its edge.
    */
  private def withOptionalRoundRectClip(
    surface: RenderSurface,
    rect: LayoutRect,
    framePx: Option[PixelRect],
    corners: RoundedCorners,
    radiusPx: Int
  )(render: => Unit): Unit =
    surface.panelOutlines match
      case Some(outlines) if framePx.isDefined =>
        framePx.foreach(outlines.withRoundPixelClip(_, corners, radiusPx)(render))
      case Some(outlines) if corners.any && radiusPx > 0 =>
        outlines.withRoundRectClip(rect.x, rect.y, rect.width, rect.height, corners, radiusPx)(render)
      case Some(outlines) => outlines.withRectClip(rect.x, rect.y, rect.width, rect.height)(render)
      case None           => render

  private def drawComposition(
    surface: RenderSurface,
    composition: ResolvedSurfaceComposition,
    theme: Theme,
    cursorVisible: Boolean,
    fg: RenderColor,
    bg: RenderColor,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    textInsetPx: Double,
    highlightRadiusPx: Int
  ): Unit =
    // The new-tab box paints last: a tab's close box is shifted right by the text inset, and its background reaches
    // over the cells beside it, which would wipe out half of the glyph.
    val (newTabBoxes, otherBoxes) = composition.paintBoxes.partition(isNewTab)
    (otherBoxes ++ newTabBoxes).flatMap(LabelledField.drawnAs).foreach { box =>
      box.text.foreach { text =>
        val rect  = box.rect
        val x     = math.round(rect.x).toInt
        val y     = math.round(rect.y).toInt
        val width = math.round(rect.width).toInt
        val row = overlayRowFor(box, text, highlightRadiusPx, textInsetPx)
          .copy(
            endsByPixel = composition.frame.isDefined,
            backgroundColor = Option.when(box.fieldInUse)(theme.fieldFill)
          )
        def paint(): Unit = OverlayRowPainter.renderRow(
          surface,
          x,
          y,
          width,
          row,
          theme,
          cursorVisible,
          defaultForeground = Some(fg),
          defaultBackground = Some(bg),
          // A bold box is measured in the face it is drawn in, or its clip ends short of its last letter.
          font = if box.bold then font.copy(bold = true) else font,
          cellMetrics = cellMetrics,
          advances = advances,
          // Shifted right by the inset, the new-tab glyph at the strip's last cell would run off the strip, and an
          // inactive tab's `x`, which takes that tab's last padding cell, would run past the tab into the gap.
          textInsetPx = if isNewTab(box) || isPaddingCellClose(box) then 0.0 else textInsetPx,
          // `rect.y` may carry a fractional row offset (a sub-row `itemGapRows` gap) that `y` above already rounded
          // away -- pixel positioning must come from the box's own exact offset, not from that rounded cell row, or a
          // fractional gap renders as no gap at all.
          pixelY = Some(math.round(rect.y * cellMetrics.lineHeight).toInt),
          pixelHeight = Some(math.round(math.max(1.0, rect.height) * cellMetrics.lineHeight).toInt)
        )
        if box.bold then surface.enableStyle(TextStyle.bold)
        if box.selected && highlightRadiusPx > 0 && isCloseBox(box) then
          // The active tab's close box fills a square, which would poke out past the pill's rounded right corners.
          val tabEnd = RoundedCorners(topLeft = false, topRight = true, bottomRight = true, bottomLeft = false)
          surface.panelOutlines.fold(paint())(
            _.withRoundRectClip(x, y, width + TabBarSurfaceComposition.PaddingCells, 1, tabEnd, highlightRadiusPx)(
              paint()
            )
          )
        else paint()
        if box.bold then surface.disableStyle(TextStyle.bold)
      }
    }

  private def isCloseBox(box: SurfacePaintBox): Boolean =
    box.focusId.exists(id => TabBarSurfaceComposition.closeBufferIdOf(id).nonEmpty)

  /** A close box that is not the active tab's: it is drawn in its tab's padding cell, with nothing after it to spill
    * into.
    */
  private def isPaddingCellClose(box: SurfacePaintBox): Boolean = isCloseBox(box) && !box.selected

  private def isNewTab(box: SurfacePaintBox): Boolean =
    box.focusId.contains(TabBarSurfaceComposition.NewTabFocusId)

  /** A box with a tone but no segments of its own paints as one implicit segment carrying that tone, so the tone goes
    * through the same selected-wins colour rules as any segment's. Explicit segments keep their own tones. An inline
    * row may leave out the head of its text, as a long path does, so its caret is counted back from the end.
    */
  private def overlayRowFor(
    box: SurfacePaintBox,
    text: String,
    highlightRadiusPx: Int,
    textInsetPx: Double
  ): OverlayRow =
    val tonedWhole = box.segments.isEmpty && box.tone != OverlayTone.Normal
    val shown =
      if box.layout == SurfacePaintLayout.Inline && box.segments.nonEmpty then OverlaySegment.spelled(box.segments)
      else text
    val leftOut  = text.length - shown.length
    val selected = box.selected && !box.fieldInUse
    OverlayRow(
      plainText = shown,
      segmentHighlightRadiusPx = highlightRadiusPx,
      segmentInsetPx = textInsetPx,
      selected = selected,
      cursorColumn = box.cursorOffset.map(offset => (offset - leftOut).max(0)),
      preedit = box.preedit.map(_.shifted(-leftOut)),
      ghost = box.completion,
      segments = if tonedWhole then List(OverlaySegment(text, selected = selected, tone = box.tone)) else box.segments,
      layout =
        if tonedWhole then OverlayRowLayout.Plain
        else
          box.layout match
            case SurfacePaintLayout.Plain              => OverlayRowLayout.Plain
            case SurfacePaintLayout.Split              => OverlayRowLayout.Split
            case SurfacePaintLayout.Inline             => OverlayRowLayout.Plain
            case SurfacePaintLayout.Columns            => OverlayRowLayout.Columns
            case SurfacePaintLayout.Distributed        => OverlayRowLayout.Distributed
            case SurfacePaintLayout.List(shape, parts) => OverlayRowLayout.List(shape, parts)
    )
