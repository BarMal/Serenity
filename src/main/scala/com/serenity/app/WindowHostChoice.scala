package com.serenity.app

/** The window system the GUI opens its window through: SDL's on Linux (#2380), Swing's elsewhere, unless
  * `--window-host` names one.
  */
enum WindowHostChoice(val key: String):
  case Swing extends WindowHostChoice("swing")
  case Sdl3  extends WindowHostChoice("sdl3")

  /** What the timing lines call the thing that presents a frame: Swing's window has a renderer to name, SDL's has one.
    */
  def timedAs(renderer: String): String = this match
    case Swing => renderer
    case Sdl3  => key

object WindowHostChoice:

  def fromKey(key: String): Option[WindowHostChoice] = values.find(_.key == key)

  def defaultFor(osName: String): WindowHostChoice =
    if osName.toLowerCase(java.util.Locale.ROOT).contains("linux") then Sdl3 else Swing

/** The window host to open, and whether `--window-host` named it rather than the platform's default choosing it. */
final case class WindowHostRequest(choice: WindowHostChoice, named: Boolean)
