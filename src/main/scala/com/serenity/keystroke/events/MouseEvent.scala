package com.serenity.keystroke.events

import com.serenity.ui.layout.CellMetrics

sealed trait MouseInputEvent:
  def col: Int
  def row: Int
  def pixelX: Option[Int]
  def pixelY: Option[Int]
  def shiftDown: Boolean
  def button: MouseButton

enum MouseButton:
  case Primary, Secondary, Middle, Other

/** Metrics used by the renderer when this mouse input was captured. */
final case class MouseRenderMetrics(code: CellMetrics, ui: CellMetrics)

final case class MouseClick(
    col: Int,
    row: Int,
    pixelX: Option[Int] = None,
    pixelY: Option[Int] = None,
    clickCount: Int = 1,
    shiftDown: Boolean = false,
    button: MouseButton = MouseButton.Primary,
    renderMetrics: Option[MouseRenderMetrics] = None
) extends MouseInputEvent

final case class MousePress(
    col: Int,
    row: Int,
    pixelX: Option[Int] = None,
    pixelY: Option[Int] = None,
    shiftDown: Boolean = false,
    button: MouseButton = MouseButton.Primary,
    // Which press of a double or triple click this is.
    clickCount: Int = 1
) extends MouseInputEvent

/** A middle click carrying the Linux primary selection's text, read before the click is applied (#3143): the caret goes
  * where it lands and the text is pasted there.
  */
final case class PrimaryPaste(click: MouseClick, text: String) extends MouseInputEvent:
  def col: Int            = click.col
  def row: Int            = click.row
  def pixelX: Option[Int] = click.pixelX
  def pixelY: Option[Int] = click.pixelY
  def shiftDown: Boolean  = click.shiftDown
  def button: MouseButton = click.button

final case class MouseDrag(
    col: Int,
    row: Int,
    pixelX: Option[Int] = None,
    pixelY: Option[Int] = None,
    shiftDown: Boolean = false,
    button: MouseButton = MouseButton.Primary
) extends MouseInputEvent

final case class MouseMove(
    col: Int,
    row: Int,
    pixelX: Option[Int] = None,
    pixelY: Option[Int] = None,
    shiftDown: Boolean = false,
    button: MouseButton = MouseButton.Primary
) extends MouseInputEvent

/** A vertical wheel step at the pointer's cell, `lines` positive towards the end. The list panel under the pointer
  * scrolls; anywhere else the step is [[scroll]] for the focused component.
  */
final case class MouseWheel(
    col: Int,
    row: Int,
    lines: Int,
    pixelX: Option[Int] = None,
    pixelY: Option[Int] = None,
    shiftDown: Boolean = false,
    button: MouseButton = MouseButton.Other
) extends MouseInputEvent:

  def scroll: ScrollEvent = if lines < 0 then ScrollUp(-lines) else ScrollDown(lines)
