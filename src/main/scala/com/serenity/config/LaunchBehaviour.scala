package com.serenity.config

/** What Serenity opens to when it starts without a file to open (#2422). */
enum LaunchBehaviour(val configKey: String):
  /** The start page, which offers the last session among its choices. */
  case StartPage extends LaunchBehaviour("start-page")

  /** The last session itself, or the start page, saying why, when there is none to open. */
  case LastSession extends LaunchBehaviour("last-session")

object LaunchBehaviour:

  def fromConfigKey(value: String): Option[LaunchBehaviour] =
    values.find(_.configKey == value.trim.toLowerCase)
