package com.serenity.ui.host

import com.serenity.config.WindowChromeMode

/** Which window draws its own title bar, read from `window.chrome`, the OS and the environment alone, so a window that
  * loads no AWT can ask too.
  *
  * Under a tiling compositor `Auto` keeps the system's decorations: the compositor manages, borders and rounds (or
  * deliberately doesn't round) every window itself, and normally draws no title bar at all.
  */
object WindowChromePolicy:

  /** The Swing window also keeps them on the native Wayland toolkit, which never lets a client place its own window, so
    * a drawn title bar could not be dragged.
    */
  def customOnSwing(
    chromeMode: WindowChromeMode,
    osName: String,
    env: Map[String, String],
    nativeWaylandToolkit: Boolean
  ): Boolean =
    chromeMode == WindowChromeMode.Custom ||
      (chromeMode == WindowChromeMode.Auto && isLinux(osName) && !isTilingCompositor(env) && !nativeWaylandToolkit)

  /** SDL hands the move to the compositor itself, so Wayland is no reason to keep the system's title bar; macOS keeps
    * its own whatever is asked, as the menu bar is the screen's there.
    */
  def customOnSdl(chromeMode: WindowChromeMode, osName: String, env: Map[String, String]): Boolean =
    !isMac(osName) && (chromeMode == WindowChromeMode.Custom ||
      (chromeMode == WindowChromeMode.Auto && isLinux(osName) && !isTilingCompositor(env)))

  private val TilingCompositorSockets =
    List("HYPRLAND_INSTANCE_SIGNATURE", "SWAYSOCK", "I3SOCK", "NIRI_SOCKET")

  private val TilingDesktopNames =
    Set("hyprland", "sway", "i3", "niri", "river", "bspwm", "qtile", "xmonad")

  def isTilingCompositor(env: Map[String, String]): Boolean =
    TilingCompositorSockets.exists(key => env.get(key).exists(_.trim.nonEmpty)) ||
      env
        .get("XDG_CURRENT_DESKTOP")
        .exists(_.split(':').exists(name => TilingDesktopNames.contains(name.trim.toLowerCase(java.util.Locale.ROOT))))

  private def isLinux(osName: String): Boolean = osName.toLowerCase(java.util.Locale.ROOT).contains("linux")
  private def isMac(osName: String): Boolean   = osName.toLowerCase(java.util.Locale.ROOT).contains("mac")
