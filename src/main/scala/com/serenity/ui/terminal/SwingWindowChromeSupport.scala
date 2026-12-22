package com.serenity.ui.terminal

import java.awt.*
import java.util.concurrent.atomic.AtomicReference
import javax.swing.JComponent

import com.serenity.config.WindowChromeMode
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.terminal.AwtColours.toAwt
import com.serenity.ui.theme.Theme

/** Pure geometry, palette, and control-layout logic for the custom window chrome (title bar, control buttons). Mixed
  * into [[SwingWindow]]'s companion object so this stays `SwingWindow.XyzMetrics` etc. to every caller, while living in
  * its own file to keep `SwingWindow.scala` within the architecture ratchet's line target.
  */
private[terminal] trait SwingWindowChromeSupport:

  final case class ChromeMetrics(
      titleBarHeight: Int,
      buttonWidth: Int,
      margin: Int,
      minWidth: Int,
      minHeight: Int,
      titleFontSize: Int
  ):
    def controlFont: Font       = new Font(Font.SANS_SERIF, Font.PLAIN, titleFontSize)
    def buttonSize: Dimension   = new Dimension(buttonWidth, titleBarHeight)
    def spacerSize: Dimension   = new Dimension(3 * buttonWidth, titleBarHeight)
    def titleBarSize: Dimension = new Dimension(0, titleBarHeight)

  object ChromeMetrics:
    private val BaseTitleBarHeight = 32
    private val BaseButtonWidth    = 46
    private val BaseMargin         = 6
    private val BaseTitleFontSize  = 13

    def fromCellMetrics(metrics: CellMetrics): ChromeMetrics =
      val scale = (metrics.lineHeight.toDouble / SwingWindow.DefaultMetrics.lineHeight.toDouble).max(1.0)
      ChromeMetrics(
        titleBarHeight = scaledInt(BaseTitleBarHeight, scale),
        buttonWidth = scaledInt(BaseButtonWidth, scale),
        margin = scaledInt(BaseMargin, scale),
        minWidth = scaledInt(SwingWindow.BaseMinWidth, scale),
        minHeight = scaledInt(SwingWindow.BaseMinHeight, scale),
        titleFontSize = scaledInt(BaseTitleFontSize, scale)
      )

    private def scaledInt(value: Int, scale: Double): Int =
      math.round(value.toDouble * scale).toInt.max(1)

  /** Under a tiling compositor `Auto` falls back to native decorations: the compositor manages, borders and rounds (or
    * deliberately doesn't round) every window itself, and normally draws no title bar at all. So does the native
    * Wayland toolkit: Wayland never lets a client place its own window, so the custom title bar could not be dragged.
    */
  private[serenity] def shouldUseCustomChrome(
    chromeMode: WindowChromeMode,
    osName: String,
    env: Map[String, String],
    nativeWaylandToolkit: Boolean = false
  ): Boolean =
    chromeMode == WindowChromeMode.Custom ||
      (chromeMode == WindowChromeMode.Auto &&
        osName.toLowerCase(java.util.Locale.ROOT).contains("linux") &&
        !isTilingCompositor(env) &&
        !nativeWaylandToolkit)

  private[serenity] def menuBarPlacement(osName: String, usesCustomChrome: Boolean): MenuBarPlacement =
    if osName.toLowerCase(java.util.Locale.ROOT).contains("mac") then MenuBarPlacement.ScreenMenuBar
    else if usesCustomChrome then MenuBarPlacement.UnderCustomTitleBar
    else MenuBarPlacement.FrameMenuBar

  private[serenity] def isNativeWaylandToolkit(toolkitClassName: String): Boolean =
    toolkitClassName == "sun.awt.wl.WLToolkit"

  private val TilingCompositorSockets =
    scala.List("HYPRLAND_INSTANCE_SIGNATURE", "SWAYSOCK", "I3SOCK", "NIRI_SOCKET")

  private val TilingDesktopNames =
    Set("hyprland", "sway", "i3", "niri", "river", "bspwm", "qtile", "xmonad")

  private[serenity] def isTilingCompositor(env: Map[String, String]): Boolean =
    TilingCompositorSockets.exists(key => isSet(env, key)) ||
      env
        .get("XDG_CURRENT_DESKTOP")
        .exists(_.split(':').exists(name => TilingDesktopNames.contains(name.trim.toLowerCase(java.util.Locale.ROOT))))

  private def isSet(env: Map[String, String], key: String): Boolean =
    env.get(key).exists(_.trim.nonEmpty)

  /** Paint `canvas`'s opaque black background into `g`, limited to its clip within `width` x `height`, so a frame whose
    * own background is alpha 0 still presents opaque pixels.
    */
  private[serenity] def paintCanvasBackground(g: Graphics2D, width: Int, height: Int): Unit =
    val panel  = new Rectangle(0, 0, width, height)
    val region = Option(g.getClipBounds).fold(panel)(_.intersection(panel))
    if !region.isEmpty then
      g.setColor(Color.BLACK)
      g.fillRect(region.x, region.y, region.width, region.height)

  private[serenity] def setAccessibleNameIfAvailable(component: JComponent, name: String): Unit =
    Option(component.getAccessibleContext).foreach(_.setAccessibleName(name))

  enum ChromeControlKind(val accessibleName: String):
    case Minimize extends ChromeControlKind("Minimize")
    case Maximize extends ChromeControlKind("Maximize")
    case Restore  extends ChromeControlKind("Restore")
    case Close    extends ChromeControlKind("Close")

  enum ChromeControlPlacement:
    case Left
    case Right

  final case class ChromeControlLayout(placement: ChromeControlPlacement, controls: scala.List[ChromeControlKind]):

    def flowAlignment: Int =
      placement match
        case ChromeControlPlacement.Left  => FlowLayout.LEFT
        case ChromeControlPlacement.Right => FlowLayout.RIGHT

  object ChromeControlLayout:
    val WindowsOrder: scala.List[ChromeControlKind] =
      scala.List(ChromeControlKind.Minimize, ChromeControlKind.Maximize, ChromeControlKind.Close)
    val MacOrder: scala.List[ChromeControlKind] =
      scala.List(ChromeControlKind.Close, ChromeControlKind.Minimize, ChromeControlKind.Maximize)

    def current: ChromeControlLayout =
      forOs(System.getProperty("os.name", ""))

    def forOs(osName: String): ChromeControlLayout =
      if osName.toLowerCase(java.util.Locale.ROOT).contains("mac") then
        ChromeControlLayout(ChromeControlPlacement.Left, MacOrder)
      else ChromeControlLayout(ChromeControlPlacement.Right, WindowsOrder)

  final case class ChromeIconLine(x1: Int, y1: Int, x2: Int, y2: Int)

  final case class ChromeControlState(
      hovered: Boolean = false,
      pressed: Boolean = false,
      focused: Boolean = false
  )

  object ChromeControlPaint:

    def background(kind: ChromeControlKind, palette: ChromePalette, state: ChromeControlState): Color =
      if state.pressed && kind == ChromeControlKind.Close then palette.closePressedBackground
      else if state.pressed then palette.buttonPressedBackground
      else if state.hovered && kind == ChromeControlKind.Close then palette.closeHoverBackground
      else if state.hovered then palette.buttonHoverBackground
      else palette.titleBackground

    def foreground(kind: ChromeControlKind, palette: ChromePalette, state: ChromeControlState): Color =
      if (state.hovered || state.pressed) && kind == ChromeControlKind.Close then palette.closeHoverForeground
      else palette.titleForeground

    def focusBorder(palette: ChromePalette, state: ChromeControlState): Option[Color] =
      Option.when(state.focused)(palette.focusBorder)

  object ChromeIconGeometry:

    def lines(kind: ChromeControlKind, width: Int, height: Int): scala.List[ChromeIconLine] =
      val box     = iconBox(width, height)
      val left    = box.x
      val right   = box.x + box.width
      val top     = box.y
      val bottom  = box.y + box.height
      val middleY = box.y + box.height / 2
      kind match
        case ChromeControlKind.Minimize =>
          scala.List(ChromeIconLine(left, middleY + box.height / 3, right, middleY + box.height / 3))
        case ChromeControlKind.Maximize =>
          scala.List(
            ChromeIconLine(left, top, right, top),
            ChromeIconLine(right, top, right, bottom),
            ChromeIconLine(right, bottom, left, bottom),
            ChromeIconLine(left, bottom, left, top)
          )
        case ChromeControlKind.Restore =>
          val offset = math.max(2, box.width / 4)
          scala.List(
            ChromeIconLine(left + offset, top, right, top),
            ChromeIconLine(right, top, right, bottom - offset),
            ChromeIconLine(left, top + offset, right - offset, top + offset),
            ChromeIconLine(right - offset, top + offset, right - offset, bottom),
            ChromeIconLine(right - offset, bottom, left, bottom),
            ChromeIconLine(left, bottom, left, top + offset)
          )
        case ChromeControlKind.Close =>
          scala.List(
            ChromeIconLine(left, top, right, bottom),
            ChromeIconLine(right, top, left, bottom)
          )

    def strokeWidth(height: Int): Int =
      math.max(1, math.round(height.toDouble / 16.0).toInt)

    private def iconBox(width: Int, height: Int): Rectangle =
      val size = math.max(8, math.min(width, height) / 3)
      new Rectangle((width - size) / 2, (height - size) / 2, size, size)

  final case class ChromePalette(
      titleBackground: Color,
      titleForeground: Color,
      border: Color,
      buttonHoverBackground: Color,
      buttonPressedBackground: Color,
      closeHoverBackground: Color,
      closePressedBackground: Color,
      closeHoverForeground: Color,
      focusBorder: Color
  )

  object ChromePalette:

    def fromTheme(theme: Theme): ChromePalette =
      ChromePalette(
        titleBackground = theme.panel.background.toAwt,
        titleForeground = theme.panel.foreground.toAwt,
        border = theme.panelBorder.toAwt,
        buttonHoverBackground = theme.highlighted.background.mixOver(theme.panel.background, 0.24).toAwt,
        buttonPressedBackground = theme.highlighted.background.mixOver(theme.panel.background, 0.38).toAwt,
        closeHoverBackground = theme.error.foreground.toAwt,
        closePressedBackground = theme.error.foreground.mixOver(theme.background, 0.82).toAwt,
        closeHoverForeground = theme.background.toAwt,
        focusBorder = theme.highlighted.foreground.toAwt
      )

  /** Avoids redundant native DWM updates while preserving applications for palette changes. */
  /** Remembers the last chrome palette applied, so re-syncing an unchanged theme every frame posts no toolkit work. */
  final private[serenity] class ChromePaletteCache:
    private val paletteRef = new AtomicReference[Option[ChromePalette]](None)

    def recordIfChanged(palette: ChromePalette, supported: Boolean): Boolean =
      supported && paletteRef.getAndSet(Some(palette)) != Some(palette)

  final case class TitleBarDragDecision(restoreFirst: Boolean, moveDelta: Option[(Int, Int)])

  private[serenity] def titleBarDragDecision(
    maximized: Boolean,
    anchorX: Int,
    anchorY: Int,
    pointerX: Int,
    pointerY: Int
  ): TitleBarDragDecision =
    if maximized then TitleBarDragDecision(restoreFirst = true, moveDelta = None)
    else TitleBarDragDecision(restoreFirst = false, moveDelta = Some((pointerX - anchorX, pointerY - anchorY)))
