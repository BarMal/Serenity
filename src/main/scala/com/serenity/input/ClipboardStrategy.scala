package com.serenity.input

/** Which kind of front end the clipboard serves. */
enum ClipboardHost:
  case Window
  case Terminal

/** The clipboard implementation to use, chosen from probed capabilities. */
enum ClipboardStrategy:
  case Win32
  case Osc52
  case ExternalTool(tool: ExternalClipboardTool)
  case InProcess

object ClipboardStrategy:

  /** The one place a clipboard is chosen, for the window, the terminal and every copy either makes. Each OS's own
    * clipboard comes first: pbcopy/pbpaste on macOS, the Win32 clipboard on Windows, and on Linux the tool for the
    * desktop session. Without one, a terminal still has OSC 52; a window keeps copies inside Serenity.
    */
  def forHost(
    host: ClipboardHost,
    osName: String,
    env: Map[String, String],
    isOnPath: String => Boolean
  ): ClipboardStrategy =
    val os = osName.toLowerCase
    val native =
      if os.contains("mac") || os.contains("darwin") then Some(ExternalTool(ExternalClipboardTool.Pbcopy))
      else if os.contains("win") then Some(Win32)
      else ExternalClipboardTool.forSession(env, isOnPath).map(ExternalTool(_))
    native.getOrElse(
      host match
        case ClipboardHost.Window   => InProcess
        case ClipboardHost.Terminal => Osc52
    )

  /** Where a window keeps the primary selection (#3143), given where its clipboard goes: through the same tool on an
    * X11 or Wayland desktop, inside Serenity on one with no tool, and nowhere on macOS and Windows, which have none. A
    * terminal's emulator keeps its own.
    */
  def primaryFor(clipboard: ClipboardStrategy): Option[ClipboardStrategy] =
    clipboard match
      case ExternalTool(tool) if tool.primaryCommands.nonEmpty => Some(clipboard)
      case InProcess                                           => Some(InProcess)
      case ExternalTool(_) | Win32 | Osc52                     => None
