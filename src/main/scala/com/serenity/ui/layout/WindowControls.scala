package com.serenity.ui.layout

import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.Theme

/** The minimise, maximise or restore, and close controls of a title bar the application draws, whichever host draws it:
  * their order, their icons and their colours.
  */
enum WindowControlKind(val accessibleName: String):
  case Minimize extends WindowControlKind("Minimize")
  case Maximize extends WindowControlKind("Maximize")
  case Restore  extends WindowControlKind("Restore")
  case Close    extends WindowControlKind("Close")

enum WindowControlPlacement:
  case Left, Right

final case class WindowControlLayout(placement: WindowControlPlacement, controls: List[WindowControlKind])

object WindowControlLayout:

  val WindowsOrder: List[WindowControlKind] =
    List(WindowControlKind.Minimize, WindowControlKind.Maximize, WindowControlKind.Close)

  val MacOrder: List[WindowControlKind] =
    List(WindowControlKind.Close, WindowControlKind.Minimize, WindowControlKind.Maximize)

  def forOs(osName: String): WindowControlLayout =
    if osName.toLowerCase(java.util.Locale.ROOT).contains("mac") then
      WindowControlLayout(WindowControlPlacement.Left, MacOrder)
    else WindowControlLayout(WindowControlPlacement.Right, WindowsOrder)

final case class WindowControlState(hovered: Boolean = false, pressed: Boolean = false, focused: Boolean = false)

/** A stroke of a control's icon, in pixels from the control's top left. */
final case class IconLine(x1: Int, y1: Int, x2: Int, y2: Int)

object WindowControlIcon:

  def lines(kind: WindowControlKind, width: Int, height: Int): List[IconLine] =
    val size    = math.max(8, math.min(width, height) / 3)
    val left    = (width - size) / 2
    val top     = (height - size) / 2
    val right   = left + size
    val bottom  = top + size
    val middleY = top + size / 2
    kind match
      case WindowControlKind.Minimize =>
        List(IconLine(left, middleY + size / 3, right, middleY + size / 3))
      case WindowControlKind.Maximize =>
        List(
          IconLine(left, top, right, top),
          IconLine(right, top, right, bottom),
          IconLine(right, bottom, left, bottom),
          IconLine(left, bottom, left, top)
        )
      case WindowControlKind.Restore =>
        val offset = math.max(2, size / 4)
        List(
          IconLine(left + offset, top, right, top),
          IconLine(right, top, right, bottom - offset),
          IconLine(left, top + offset, right - offset, top + offset),
          IconLine(right - offset, top + offset, right - offset, bottom),
          IconLine(right - offset, bottom, left, bottom),
          IconLine(left, bottom, left, top + offset)
        )
      case WindowControlKind.Close =>
        List(IconLine(left, top, right, bottom), IconLine(right, top, left, bottom))

  def strokeWidth(height: Int): Int = math.max(1, math.round(height.toDouble / 16.0).toInt)

  /** [[lines]] as pixel rects, `x, y, width, height` four ints each, for a surface that fills rects in one batch: a
    * straight stroke is one rect, a diagonal one a stroke-sized square at each of its steps.
    */
  def pixelRects(kind: WindowControlKind, width: Int, height: Int): IArray[Int] =
    val stroke = strokeWidth(height)
    val half   = stroke / 2
    IArray.from(lines(kind, width, height).flatMap { line =>
      val (dx, dy) = (line.x2 - line.x1, line.y2 - line.y1)
      if dy == 0 then List(math.min(line.x1, line.x2), line.y1 - half, math.abs(dx) + stroke, stroke)
      else if dx == 0 then List(line.x1 - half, math.min(line.y1, line.y2), stroke, math.abs(dy) + stroke)
      else
        val steps = math.max(math.abs(dx), math.abs(dy))
        (0 to steps).toList.flatMap { step =>
          List(line.x1 + dx * step / steps - half, line.y1 + dy * step / steps - half, stroke, stroke)
        }
    })

/** A title bar's colours, of whatever colour type the host paints with. */
final case class WindowControlPalette[C](
    titleBackground: C,
    titleForeground: C,
    border: C,
    buttonHoverBackground: C,
    buttonPressedBackground: C,
    closeHoverBackground: C,
    closePressedBackground: C,
    closeHoverForeground: C,
    focusBorder: C
):

  def map[D](convert: C => D): WindowControlPalette[D] =
    WindowControlPalette(
      convert(titleBackground),
      convert(titleForeground),
      convert(border),
      convert(buttonHoverBackground),
      convert(buttonPressedBackground),
      convert(closeHoverBackground),
      convert(closePressedBackground),
      convert(closeHoverForeground),
      convert(focusBorder)
    )

object WindowControlPalette:

  def fromTheme(theme: Theme): WindowControlPalette[RenderColor] =
    WindowControlPalette(
      titleBackground = theme.panel.background,
      titleForeground = theme.panel.foreground,
      border = theme.panelBorder,
      buttonHoverBackground = theme.highlighted.background.mixOver(theme.panel.background, 0.24),
      buttonPressedBackground = theme.highlighted.background.mixOver(theme.panel.background, 0.38),
      closeHoverBackground = theme.error.foreground,
      closePressedBackground = theme.error.foreground.mixOver(theme.background, 0.82),
      closeHoverForeground = theme.background,
      focusBorder = theme.highlighted.foreground
    )

object WindowControlPaint:

  def background[C](kind: WindowControlKind, palette: WindowControlPalette[C], state: WindowControlState): C =
    if state.pressed && kind == WindowControlKind.Close then palette.closePressedBackground
    else if state.pressed then palette.buttonPressedBackground
    else if state.hovered && kind == WindowControlKind.Close then palette.closeHoverBackground
    else if state.hovered then palette.buttonHoverBackground
    else palette.titleBackground

  def foreground[C](kind: WindowControlKind, palette: WindowControlPalette[C], state: WindowControlState): C =
    if (state.hovered || state.pressed) && kind == WindowControlKind.Close then palette.closeHoverForeground
    else palette.titleForeground

  def focusBorder[C](palette: WindowControlPalette[C], state: WindowControlState): Option[C] =
    Option.when(state.focused)(palette.focusBorder)
