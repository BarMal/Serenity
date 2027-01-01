package com.serenity.ui.renderer

import com.serenity.ui.layout.{OverlayRow, OverlayRowLayout}

/** The face a row's text is drawn in, and so the one it is measured in. */
private[renderer] object OverlayRowFace:

  /** A selected row is drawn in the focus style, bold in every theme ([[com.serenity.ui.theme.Theme.focusStyle]]), so
    * its fit, its clip and its caret are measured bold too.
    */
  def of(row: OverlayRow, font: FontSpec): FontSpec =
    if wholeRowInFocusStyle(row) then font.copy(bold = true) else font

  /** A selected list row puts only its title in the focus style (see [[OverlayListRowRenderer]]). */
  def wholeRowInFocusStyle(row: OverlayRow): Boolean =
    row.selected && (row.layout match
      case OverlayRowLayout.List(_, _) => false
      case _                           => true)
