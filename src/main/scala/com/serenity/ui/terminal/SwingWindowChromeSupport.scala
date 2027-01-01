package com.serenity.ui.terminal

import java.awt.*
import java.util.concurrent.atomic.AtomicReference
import javax.swing.JComponent

import com.serenity.config.WindowChromeMode
import com.serenity.state.models.WindowControlKind
import com.serenity.ui.layout.{
  CellMetrics,
  IconLine,
  WindowControlIcon,
  WindowControlLayout,
  WindowControlPaint,
  WindowControlPalette,
  WindowControlPlacement,
  WindowControlState
}
import com.serenity.ui.terminal.AwtColours.toAwt
import com.serenity.ui.theme.Theme

/** Pure geometry, palette, and control-layout logic for the custom window chrome (title bar, control buttons). Mixed
  * into [[SwingWindow]]'s companion object so this stays `SwingWindow.XyzMetrics` etc. to every caller, while living in
  * its own file to keep `SwingWindow.scala` within the architecture ratchet's line target.
  */
private[terminal] trait SwingWindowChromeSupport:

  private[serenity] val WindowTitle: String = "Serenity"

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

  // The controls are the host-neutral ones (ui/host/WindowControls.scala) under the names Swing has always used.
  type ChromeControlKind = WindowControlKind
  val ChromeControlKind: WindowControlKind.type = WindowControlKind

  type ChromeControlPlacement = WindowControlPlacement
  val ChromeControlPlacement: WindowControlPlacement.type = WindowControlPlacement

  type ChromeControlLayout = WindowControlLayout

  object ChromeControlLayout:
    val WindowsOrder: scala.List[ChromeControlKind] = WindowControlLayout.WindowsOrder
    val MacOrder: scala.List[ChromeControlKind]     = WindowControlLayout.MacOrder

    def apply(placement: ChromeControlPlacement, controls: scala.List[ChromeControlKind]): ChromeControlLayout =
      WindowControlLayout(placement, controls)

    def current: ChromeControlLayout = forOs(System.getProperty("os.name", ""))

    def forOs(osName: String): ChromeControlLayout = WindowControlLayout.forOs(osName)

  extension (layout: ChromeControlLayout)

    def flowAlignment: Int =
      layout.placement match
        case WindowControlPlacement.Left  => FlowLayout.LEFT
        case WindowControlPlacement.Right => FlowLayout.RIGHT

  type ChromeIconLine = IconLine

  type ChromeControlState = WindowControlState
  val ChromeControlState: WindowControlState.type = WindowControlState

  object ChromeControlPaint:

    def background(kind: ChromeControlKind, palette: ChromePalette, state: ChromeControlState): Color =
      WindowControlPaint.background(kind, palette, state)

    def foreground(kind: ChromeControlKind, palette: ChromePalette, state: ChromeControlState): Color =
      WindowControlPaint.foreground(kind, palette, state)

    def focusBorder(palette: ChromePalette, state: ChromeControlState): Option[Color] =
      WindowControlPaint.focusBorder(palette, state)

  object ChromeIconGeometry:

    def lines(kind: ChromeControlKind, width: Int, height: Int): scala.List[ChromeIconLine] =
      WindowControlIcon.lines(kind, width, height)

    def strokeWidth(height: Int): Int = WindowControlIcon.strokeWidth(height)

  type ChromePalette = WindowControlPalette[Color]

  object ChromePalette:

    def apply(
      titleBackground: Color,
      titleForeground: Color,
      border: Color,
      buttonHoverBackground: Color,
      buttonPressedBackground: Color,
      closeHoverBackground: Color,
      closePressedBackground: Color,
      closeHoverForeground: Color,
      focusBorder: Color
    ): ChromePalette =
      WindowControlPalette(
        titleBackground,
        titleForeground,
        border,
        buttonHoverBackground,
        buttonPressedBackground,
        closeHoverBackground,
        closePressedBackground,
        closeHoverForeground,
        focusBorder
      )

    def fromTheme(theme: Theme): ChromePalette = WindowControlPalette.fromTheme(theme).map(_.toAwt)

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
