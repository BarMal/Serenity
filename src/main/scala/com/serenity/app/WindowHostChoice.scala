package com.serenity.app

/** The window system the GUI opens its window through. SDL's is on trial (#2380), so only `--window-host` asks for it.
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
