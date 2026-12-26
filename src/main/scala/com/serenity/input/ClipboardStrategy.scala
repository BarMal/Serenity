package com.serenity.input

/** Which kind of front end the clipboard serves. */
enum ClipboardHost:
  case Window
  case Terminal

/** The clipboard implementation to use, chosen from probed capabilities. */
enum ClipboardStrategy:
  case Awt
  case Osc52
  case ExternalTool(tool: ExternalClipboardTool)

  /** The clipboard the window system itself offers, such as SDL's. */
  case Host
  case InProcess

object ClipboardStrategy:

  /** The one place a clipboard is chosen, for the window, the terminal and every copy either makes. Each OS's own
    * clipboard comes first: pbcopy/pbpaste on macOS, the system clipboard on Windows, and on Linux the tool for the
    * desktop session. Without one, a terminal still has OSC 52; a window keeps copies inside Serenity.
    *
    * A window whose window system has a clipboard of its own (`windowHasClipboard`) uses it on Windows, where the
    * system clipboard would otherwise load AWT, and on Linux when no tool is installed. A Linux tool still comes first:
    * it keeps serving a copy after Serenity exits, and the copy a window holds goes when the window closes.
    */
  def forHost(
    host: ClipboardHost,
    osName: String,
    env: Map[String, String],
    isOnPath: String => Boolean,
    windowHasClipboard: Boolean = false
  ): ClipboardStrategy =
    val os           = osName.toLowerCase
    val ownClipboard = Option.when(windowHasClipboard && host == ClipboardHost.Window)(Host)
    val native =
      if os.contains("mac") || os.contains("darwin") then Some(ExternalTool(ExternalClipboardTool.Pbcopy))
      else if os.contains("win") then ownClipboard.orElse(Some(Awt))
      else ExternalClipboardTool.forSession(env, isOnPath).map(ExternalTool(_)).orElse(ownClipboard)
    native.getOrElse(
      host match
        case ClipboardHost.Window   => InProcess
        case ClipboardHost.Terminal => Osc52
    )

  /** Where a window keeps the primary selection (#3143), given where its clipboard goes: through the same tool on an
    * X11 or Wayland desktop, inside Serenity on one with no tool, and nowhere on macOS and Windows, which have none. A
    * terminal's emulator keeps its own. A window system's own clipboard (`Host`) goes with its own primary selection,
    * which the window system offers only where the desktop has one.
    */
  def primaryFor(clipboard: ClipboardStrategy): Option[ClipboardStrategy] =
    clipboard match
      case ExternalTool(tool) if tool.primaryCommands.nonEmpty => Some(clipboard)
      case InProcess                                           => Some(InProcess)
      case Host                                                => Some(Host)
      case ExternalTool(_) | Awt | Osc52                       => None

  /** Prefer a clipboard shared with the rest of the system over anything terminal-local: AWT reuse when a display is
    * reachable, OSC 52 when the terminal shell exposes a writer, an external CLI tool next, and an in-process clipboard
    * scoped to this run of Serenity as the last resort.
    */
  def select(
    hasDisplay: Boolean,
    hasTerminalWriter: Boolean,
    externalTool: Option[ExternalClipboardTool]
  ): ClipboardStrategy =
    if hasDisplay then Awt
    else if hasTerminalWriter then Osc52
    else
      externalTool match
        case Some(tool) => ExternalTool(tool)
        case None       => InProcess
