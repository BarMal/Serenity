package com.serenity.ui.renderer

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}

/** Paints one row of a floating surface: the row's background, then its glyphs in whatever arrangement its
  * [[OverlayRowLayout]] calls for, then its caret. Split out of [[TextOverlayRenderer]], which owns the surface as a
  * whole -- its frame, border, material and content resolution -- and delegates each row here. Sits alongside
  * [[OverlaySegmentRowRenderer]] and [[OverlayColumnRowRenderer]], which it dispatches to for the multi-segment row
  * shapes.
  */
private[renderer] object OverlayRowPainter:

  def renderRow(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    cursorVisible: Boolean,
    defaultForeground: Option[RenderColor],
    defaultBackground: Option[RenderColor],
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    textInsetPx: Double,
    pixelY: Option[Int] = None,
    pixelHeight: Option[Int] = None
  ): Unit =
    surface.text.withLogicalPixelRow(y, pixelY.getOrElse(cellMetrics.toPixelY(y))) {
      renderRowAt(
        surface,
        x,
        y,
        width,
        row,
        theme,
        cursorVisible,
        defaultForeground,
        defaultBackground,
        font,
        cellMetrics,
        advances,
        textInsetPx,
        pixelY,
        pixelHeight
      )
    }

  private def renderRowAt(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    cursorVisible: Boolean,
    defaultForeground: Option[RenderColor],
    defaultBackground: Option[RenderColor],
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    textInsetPx: Double,
    pixelY: Option[Int],
    pixelHeight: Option[Int]
  ): Unit =
    val rowView = scrolledRowView(row, width)
    val baseFg  = defaultForeground.getOrElse(theme.panel.foreground)
    val baseBg  = defaultBackground.getOrElse(theme.panel.background)
    val rowBackground =
      rowView.row.backgroundColor
        .map(_.withAlpha(baseBg.alpha))
        .getOrElse(
          if rowView.row.selected then theme.selection.background.withAlpha(baseBg.alpha)
          else baseBg
        )
    val rowForeground =
      rowView.row.foregroundColor
        .map(_.withAlpha(baseFg.alpha))
        .getOrElse(if rowView.row.selected then theme.selection.foreground.withAlpha(baseFg.alpha) else baseFg)
    val rowLeftXPx  = cellMetrics.toPixelX(x)
    val rowRightXPx = cellMetrics.toPixelX(x + width)

    surface.setForegroundColor(rowForeground)
    surface.setBackgroundColor(rowBackground)
    if rowView.row.selected then
      pixelHeight.foreach { height =>
        surface.pixels.fillPixelRect(
          xPx = rowLeftXPx,
          yPx = pixelY.getOrElse(cellMetrics.toPixelY(y)),
          widthPx = rowRightXPx - rowLeftXPx,
          heightPx = height,
          color = rowBackground
        )
      }
    if wholeRowInFocusStyle(rowView.row) then surface.enableStyle(theme.focusStyle)
    CharacterRenderer.renderStringPlain(surface, x, y, " " * width)

    // Only the glyphs move. The row's background fill and its blanking pass above stay full-bleed, so a selected row
    // still spans the whole content rect and the row remains one uninterrupted click target -- the inset is about
    // where text sits inside the row, not about making the row smaller. A terminal's `withPixelTranslation` is the
    // identity, so this is structurally a no-op there rather than a rounding that happens to vanish.
    surface.pixels.withPixelTranslation(textInsetPx, 0.0) {
      renderRowGlyphs(
        surface,
        x,
        y,
        width,
        rowView,
        theme,
        cursorVisible,
        rowForeground,
        rowBackground,
        font,
        cellMetrics,
        advances,
        pixelY,
        textInsetPx
      )
    }

  private def renderRowGlyphs(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    rowView: OverlayRowView,
    theme: Theme,
    cursorVisible: Boolean,
    rowForeground: RenderColor,
    rowBackground: RenderColor,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    pixelY: Option[Int],
    textInsetPx: Double
  ): Unit =
    val rowLeftXPx  = cellMetrics.toPixelX(x)
    val rowRightXPx = cellMetrics.toPixelX(x + width)

    val glyphs = if surface.text.measuresText then withoutPreedit(rowView.row) else rowView.row
    // The caret and the pre-edit are measured in the font's own spacing, so what is typed has to be drawn in it.
    surface.text.withFontSpacing {
      glyphs.layout match
        case OverlayRowLayout.Plain =>
          // `leadingPadding` indents a Plain row (e.g. the settings-surface group-preview rows) by shrinking its
          // available width and shifting its start column, rather than baking literal spaces into `plainText` --
          // consistent with how `renderCompactDistributedRow` already honors it for the toolbar's row shape.
          val pad           = glyphs.leadingPadding.max(0).min(width)
          val indentedX     = x + pad
          val indentedWidth = width - pad
          if glyphs.segments.nonEmpty then
            OverlaySegmentRowRenderer.renderInlineSegments(
              surface,
              indentedX,
              y,
              indentedWidth,
              glyphs,
              theme,
              rowForeground,
              rowBackground,
              font
            )
          else if rowView.useMeasuredCursor && shouldUseMeasuredCursor(surface) then
            renderMeasuredPlainRow(
              surface,
              indentedX,
              pixelY.getOrElse(cellMetrics.toPixelY(y)),
              indentedWidth,
              glyphs.plainText,
              font,
              cellMetrics,
              advances,
              rowRightXPx
            )
          else CharacterRenderer.renderStringPlain(surface, indentedX, y, glyphs.plainText.take(indentedWidth))
        case OverlayRowLayout.Distributed =>
          OverlaySegmentRowRenderer.renderDistributedRow(
            surface,
            x,
            y,
            width,
            glyphs,
            theme,
            rowForeground,
            rowBackground,
            font,
            cellMetrics.charWidth,
            Some(advances),
            Some(cellMetrics)
          )
        case OverlayRowLayout.Split =>
          OverlaySegmentRowRenderer.renderSplitRow(
            surface,
            x,
            y,
            width,
            glyphs,
            theme,
            rowForeground,
            rowBackground,
            font
          )
        case OverlayRowLayout.Columns =>
          OverlayColumnRowRenderer.renderColumnRow(
            surface,
            x,
            y,
            width,
            glyphs,
            theme,
            rowForeground,
            rowBackground,
            font
          )
        case OverlayRowLayout.PriorityColumns =>
          OverlayColumnRowRenderer.renderPriorityColumnRow(
            surface,
            x,
            y,
            width,
            glyphs,
            theme,
            rowForeground,
            rowBackground,
            font
          )
        case OverlayRowLayout.List(shape, parts) =>
          OverlayListRowRenderer.render(
            surface,
            x,
            y,
            width,
            shape,
            parts,
            glyphs.selected,
            theme,
            rowForeground,
            rowBackground,
            font,
            cellMetrics,
            advances,
            pixelY,
            textInsetPx
          )
    }

    if surface.text.measuresText then
      rowView.row.preedit.foreach(
        renderPreedit(
          surface,
          x,
          width,
          pixelY.getOrElse(cellMetrics.toPixelY(y)),
          rowView,
          _,
          theme,
          rowForeground,
          rowBackground,
          font,
          cellMetrics,
          advances
        )
      )

    if cursorVisible then
      rowView.row.cursorColumn
        .flatMap(cursorColumn => cursorPlacement(rowView.row, x, width, cursorColumn, rowView.useMeasuredCursor))
        .foreach { placement =>
          if placement.useMeasured && shouldUseMeasuredCursor(surface) then
            renderMeasuredCursor(
              surface,
              placement.x,
              pixelY.getOrElse(cellMetrics.toPixelY(y)),
              placement.textBeforeCursor,
              theme,
              font,
              cellMetrics,
              advances,
              rowLeftXPx,
              rowRightXPx
            )
          else if placement.cellColumn >= 0 && placement.cellColumn < width then
            surface.setForegroundColor(theme.background)
            surface.setBackgroundColor(theme.cursor)
            CharacterRenderer.renderChar(surface, placement.x + placement.cellColumn, y, ' ')
        }

    if wholeRowInFocusStyle(rowView.row) then surface.disableStyle(theme.focusStyle)

  /** A selected list row puts only its title in the focus style (see [[OverlayListRowRenderer]]). */
  private def wholeRowInFocusStyle(row: OverlayRow): Boolean =
    row.selected && (row.layout match
      case OverlayRowLayout.List(_, _) => false
      case _                           => true)

  final private case class OverlayRowView(row: OverlayRow, useMeasuredCursor: Boolean)

  final private case class CursorPlacement(x: Int, textBeforeCursor: String, useMeasured: Boolean = false):
    def cellColumn: Int =
      textBeforeCursor.length

  private def cursorPlacement(
    row: OverlayRow,
    x: Int,
    width: Int,
    cursorColumn: Int,
    useMeasuredCursor: Boolean
  ): Option[CursorPlacement] =
    row.layout match
      case OverlayRowLayout.Plain =>
        Some(plainCursorPlacement(row, x + row.leadingPadding.max(0).min(width), cursorColumn, useMeasuredCursor))
      case OverlayRowLayout.Split =>
        splitCursorPlacement(row, x, width, cursorColumn)
      case OverlayRowLayout.Columns | OverlayRowLayout.PriorityColumns =>
        columnCursorPlacement(row, x, width, cursorColumn)
      case OverlayRowLayout.Distributed | OverlayRowLayout.List(_, _) =>
        None

  /** Each segment starts on the cell its text has in the row's, wherever the measured text before it ends, so the caret
    * is measured from the start of the segment it is in.
    */
  private def plainCursorPlacement(
    row: OverlayRow,
    x: Int,
    cursorColumn: Int,
    useMeasuredCursor: Boolean
  ): CursorPlacement =
    val column = cursorColumn.max(0).min(row.plainText.length)
    val starts = row.segments.scanLeft(0)((start, segment) => start + segment.text.length + 1).dropRight(1)
    val start  = starts.takeWhile(_ <= column).lastOption.getOrElse(0)
    CursorPlacement(x + start, row.plainText.slice(start, column), useMeasuredCursor)

  private def splitCursorPlacement(
    row: OverlayRow,
    x: Int,
    width: Int,
    cursorColumn: Int
  ): Option[CursorPlacement] =
    row.segments match
      case left :: rightSegments if rightSegments.nonEmpty =>
        val rightTexts     = rightSegments.map(_.text)
        val rightGroupText = rightTexts.mkString(" ")
        val rightStartCol  = left.text.length + 1
        val rightStartX =
          if row.cursorColumn.nonEmpty then x + rightStartCol
          else
            val rightGroupWidth = math.min(width, rightGroupText.length)
            x + math.max(0, width - rightGroupWidth)
        if cursorColumn <= left.text.length then
          Some(CursorPlacement(x, left.text.take(cursorColumn.max(0).min(left.text.length)), useMeasured = true))
        else
          val localColumn = (cursorColumn - rightStartCol).max(0).min(rightGroupText.length)
          Some(CursorPlacement(rightStartX, rightGroupText.take(localColumn), useMeasured = true))
      case _ =>
        Some(CursorPlacement(x, row.plainText.take(cursorColumn.max(0).min(row.plainText.length))))

  /** A setting's value is the third column: against the right edge when it is the last, and at the left of its column
    * when the default follows it. Both follow it in the row's text, so the caret is counted back from the value's end.
    */
  private def columnCursorPlacement(
    row: OverlayRow,
    x: Int,
    width: Int,
    cursorColumn: Int
  ): Option[CursorPlacement] =
    def inValue(
      value: OverlaySegment,
      after: List[OverlaySegment],
      columnX: Int,
      columnWidth: Int,
      alignRight: Boolean
    ) =
      val shown    = OverlayColumnRowRenderer.fitCellText(value.text, columnWidth)
      val valueEnd = row.plainText.length - after.map(_.text.length + 1).sum
      val before   = shown.take((value.text.length - (valueEnd - cursorColumn).max(0)).max(0))
      val valueX   = if alignRight then columnX + math.max(0, columnWidth - shown.length) else columnX
      Some(CursorPlacement(valueX, before, useMeasured = true))
    row.segments match
      case _ :: _ :: value :: Nil if value.selected =>
        val (labelWidth, hintWidth, valueWidth) = OverlayColumnRowRenderer.threeColumnWidths(width)
        inValue(value, Nil, x + labelWidth + hintWidth + 2, valueWidth, alignRight = true)
      case _ :: _ :: value :: default :: Nil if value.selected =>
        val (labelWidth, hintWidth, valueWidth, _) = OverlayColumnRowRenderer.fourColumnWidths(width)
        inValue(value, List(default), x + labelWidth + hintWidth + 2, valueWidth, alignRight = false)
      case _ =>
        Some(CursorPlacement(x, row.plainText.take(cursorColumn.max(0).min(row.plainText.length))))

  /** `row` with spaces where its pre-edit and the rest of the field are: [[renderPreedit]] draws those, measured, and a
    * row in segments would put wide characters elsewhere, on the cell grid.
    */
  private def withoutPreedit(row: OverlayRow): OverlayRow =
    row.preedit.fold(row) { preedit =>
      val drawnLater = preedit.end - preedit.start + preedit.after.length
      def blankedFrom(text: String, from: Int): String =
        text.take(from) + " " * drawnLater.min(text.length - from) + text.drop(from + drawnLater)
      row.copy(
        plainText = blankedFrom(row.plainText, preedit.start.max(0).min(row.plainText.length)),
        segments = preedit.segment.fold(row.segments) { index =>
          row.segments.zipWithIndex.map { (segment, at) =>
            if at == index then
              segment.copy(text = blankedFrom(segment.text, (segment.text.length - drawnLater).max(0)))
            else segment
          }
        }
      )
    }

  /** Draws the pre-edit in its place in the row, as the document shows one ([[CompositionStyling]]): underlined, the
    * clause being converted on the selection background. Its place is found as the caret's is, whatever the row's
    * layout. Only a surface that measures text has an input method composing over it; a terminal does its own.
    */
  private def renderPreedit(
    surface: RenderSurface,
    x: Int,
    width: Int,
    yPx: Int,
    rowView: OverlayRowView,
    preedit: ShownPreedit,
    theme: Theme,
    foreground: RenderColor,
    background: RenderColor,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances
  ): Unit =
    val rowStyle    = if rowView.row.selected then theme.focusStyle else TextStyle.normal
    val rightEdgePx = cellMetrics.toPixelX(x + width).toFloat
    def pxAt(column: Int): Option[Float] =
      cursorPlacement(rowView.row, x, width, column, rowView.useMeasuredCursor)
        .map(place => cellMetrics.toPixelX(place.x) + advances.advanceOf(place.textBeforeCursor, font))
    def draw(start: Int, end: Int, style: TextStyle, foreground: RenderColor, background: RenderColor): Unit =
      for
        startPx <- pxAt(start)
        endPx   <- pxAt(end).map(_.min(rightEdgePx))
        if endPx > startPx
      do
        surface.setForegroundColor(foreground)
        surface.setBackgroundColor(background)
        surface.enableStyle(style)
        surface.text.drawRunPx(
          startPx,
          yPx,
          endPx - startPx,
          cellMetrics.lineHeight,
          cellMetrics.ascent,
          rowView.row.plainText.substring(start, end)
        )
        surface.disableStyle(style)
    val from = preedit.start.max(0)
    val to   = preedit.end.min(rowView.row.plainText.length)
    val edges = (from :: to :: preedit.clauses.flatMap(clause =>
      List(preedit.start + clause.start, preedit.start + clause.end)
    )).filter(edge => edge >= from && edge <= to).distinct.sorted
    edges.zip(edges.drop(1)).foreach { (start, end) =>
      val converting = preedit.clauses.exists(clause =>
        clause.selected && start >= preedit.start + clause.start && start < preedit.start + clause.end
      )
      draw(
        start,
        end,
        rowStyle.copy(isUnderlined = true),
        if converting then theme.selection.foreground else foreground,
        if converting then theme.selection.background else background
      )
    }
    draw(to, (to + preedit.after.length).min(rowView.row.plainText.length), rowStyle, foreground, background)
    surface.setForegroundColor(foreground)
    surface.setBackgroundColor(background)

  private def scrolledRowView(row: OverlayRow, width: Int): OverlayRowView =
    val useMeasuredCursor = row.cursorColumn.nonEmpty
    val scrollOffset =
      row.layout match
        case OverlayRowLayout.Plain | OverlayRowLayout.Split =>
          row.cursorColumn match
            case Some(cursorColumn) if row.plainText.length > width =>
              math.max(0, math.min(cursorColumn - width + 1, row.plainText.length - width))
            case _ =>
              0
        case OverlayRowLayout.Columns | OverlayRowLayout.PriorityColumns | OverlayRowLayout.Distributed |
            OverlayRowLayout.List(_, _) =>
          0

    if scrollOffset == 0 then OverlayRowView(row, useMeasuredCursor)
    else
      val visibleText = row.plainText.slice(scrollOffset, scrollOffset + width)
      OverlayRowView(
        row.copy(
          plainText = visibleText,
          cursorColumn = row.cursorColumn.map(_ - scrollOffset).filter(_ >= 0),
          preedit = row.preedit.map(_.shifted(-scrollOffset)),
          segments = Nil,
          layout = OverlayRowLayout.Plain
        ),
        useMeasuredCursor
      )

  // #1105: drawRunPx is a no-op on a surface that measures no text (a terminal), so the measured path can never be
  // taken there regardless of what the font alone would call for (ligatures, proportional advances, ...). Every real
  // (GUI) surface measures text unconditionally, so this was already the de facto behaviour for GUI mode
  // -- the font-only checks previously OR'd in here never had the chance to matter on a real surface, only on a
  // cell-only one, where they were exactly the bug: they could force the measured (dropped) path even with no
  // text to measure.
  private def shouldUseMeasuredCursor(surface: RenderSurface): Boolean =
    surface.text.measuresText

  private def renderMeasuredPlainRow(
    surface: RenderSurface,
    x: Int,
    yPx: Int,
    width: Int,
    text: String,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    maxRightXPx: Int
  ): Unit =
    val visibleText = text.take(width)
    if visibleText.nonEmpty then
      val advancePx  = advances.advanceOf(visibleText, font)
      val textXPx    = cellMetrics.toPixelX(x).toFloat
      val maxWidthPx = math.max(1.0f, maxRightXPx.toFloat - textXPx)
      val widthPx    = advancePx.max(1.0f).min(maxWidthPx)
      surface.text.drawRunPx(textXPx, yPx, widthPx, cellMetrics.lineHeight, cellMetrics.ascent, visibleText)

  private def renderMeasuredCursor(
    surface: RenderSurface,
    x: Int,
    yPx: Int,
    textBeforeCursor: String,
    theme: Theme,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    minXPx: Int,
    maxRightXPx: Int
  ): Unit =
    val caret = measuredCaret(x, yPx, textBeforeCursor, font, cellMetrics, advances, minXPx, maxRightXPx)
    surface.pixels.fillPixelRect(caret.xPx, caret.yPx, caret.widthPx, caret.heightPx, theme.cursor)

  private def measuredCaret(
    x: Int,
    yPx: Int,
    textBeforeCursor: String,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    minXPx: Int,
    maxRightXPx: Int
  ): PixelRect =
    val advancePx    = advances.advanceOf(textBeforeCursor, font)
    val rawWidthPx   = math.max(2, math.round(cellMetrics.charWidth * 0.12f))
    val caretWidthPx = math.min(rawWidthPx, math.max(1, maxRightXPx - minXPx))
    val unclampedXPx = cellMetrics.toPixelX(x) + math.round(advancePx)
    val xPx          = math.max(minXPx, math.min(unclampedXPx, maxRightXPx - caretWidthPx))
    PixelRect(xPx, yPx, caretWidthPx, cellMetrics.lineHeight)

  /** Where [[renderRow]] puts the row's caret, before any pixel translation: the cell it is in on a surface that does
    * not measure text.
    */
  def caretOf(
    row: OverlayRow,
    x: Int,
    yPx: Int,
    width: Int,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    measuresText: Boolean
  ): Option[PixelRect] =
    val shown = scrolledRowView(row, width)
    for
      column    <- shown.row.cursorColumn
      placement <- cursorPlacement(shown.row, x, width, column, shown.useMeasuredCursor)
    yield
      if measuresText then
        measuredCaret(
          placement.x,
          yPx,
          placement.textBeforeCursor,
          font,
          cellMetrics,
          advances,
          cellMetrics.toPixelX(x),
          cellMetrics.toPixelX(x + width)
        )
      else
        val column = placement.x + CellWrapping.cellsOf(placement.textBeforeCursor)
        PixelRect(
          cellMetrics.toPixelX(column.min(x + width - 1).max(x)),
          cellMetrics.toPixelY(cellMetrics.toRow(yPx)),
          cellMetrics.charWidth,
          cellMetrics.lineHeight
        )
