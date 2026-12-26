package com.serenity.input

import java.nio.file.{Files, Paths}

/** The commands that write and read one selection through a clipboard tool. */
final case class ClipboardCommands(write: List[String], read: List[String])

/** An external CLI clipboard tool. `environment` is added to the editor's own when it runs. */
enum ExternalClipboardTool(
    val writeCommand: List[String],
    val readCommand: List[String],
    val environment: Map[String, String] = Map.empty
):
  case WlClipboard extends ExternalClipboardTool(List("wl-copy"), List("wl-paste", "-n"))

  case Xclip
      extends ExternalClipboardTool(
        List("xclip", "-selection", "clipboard"),
        List("xclip", "-selection", "clipboard", "-o")
      )

  case Xsel
      extends ExternalClipboardTool(List("xsel", "--clipboard", "--input"), List("xsel", "--clipboard", "--output"))

  /** Without a UTF-8 locale, which an app started from the Dock does not get, pbcopy mangles anything beyond ASCII. */
  case Pbcopy extends ExternalClipboardTool(List("pbcopy"), List("pbpaste"), Map("LC_CTYPE" -> "UTF-8"))

  /** X11's and Wayland's primary selection, what selecting text copies and a middle click pastes (#3143); macOS has no
    * counterpart.
    */
  def primaryCommands: Option[ClipboardCommands] =
    this match
      case WlClipboard => Some(ClipboardCommands(List("wl-copy", "--primary"), List("wl-paste", "--primary", "-n")))
      case Xclip =>
        Some(ClipboardCommands(List("xclip", "-selection", "primary"), List("xclip", "-selection", "primary", "-o")))
      case Xsel => Some(ClipboardCommands(List("xsel", "--primary", "--input"), List("xsel", "--primary", "--output")))
      case Pbcopy => None

object ExternalClipboardTool:

  /** Preference order: the Wayland tool first (both its write and read executables are checked), then the two X11 tools
    * most commonly preinstalled.
    */
  def detect(isOnPath: String => Boolean): Option[ExternalClipboardTool] =
    List(WlClipboard, Xclip, Xsel).find(isAvailable(isOnPath))

  def detect(): Option[ExternalClipboardTool] = detect(isExecutableOnPath)

  /** The tool for the desktop session `env` describes: the Wayland tool needs a compositor, and the X11 tools a server,
    * which a Wayland session running XWayland also has.
    */
  def forSession(env: Map[String, String], isOnPath: String => Boolean): Option[ExternalClipboardTool] =
    val wayland = if env.get("WAYLAND_DISPLAY").exists(_.nonEmpty) then List(WlClipboard) else Nil
    val x11     = if env.get("DISPLAY").exists(_.nonEmpty) then List(Xclip, Xsel) else Nil
    (wayland ++ x11).find(isAvailable(isOnPath))

  private def isAvailable(isOnPath: String => Boolean)(tool: ExternalClipboardTool): Boolean =
    tool.writeCommand.headOption.exists(isOnPath) && tool.readCommand.headOption.exists(isOnPath)

  private[input] def isExecutableOnPath(command: String): Boolean =
    sys.env
      .getOrElse("PATH", "")
      .split(java.io.File.pathSeparator)
      .toList
      .exists(dir => Files.isExecutable(Paths.get(dir, command)))
