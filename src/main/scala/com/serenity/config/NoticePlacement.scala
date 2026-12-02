package com.serenity.config

import java.util.Locale

/** Which edge of the window the notice strip (#2570 item 9) sits on. */
enum NoticePlacement(val configKey: String):
  case Top    extends NoticePlacement("top")
  case Bottom extends NoticePlacement("bottom")

object NoticePlacement:

  def fromConfigKey(value: String): Option[NoticePlacement] =
    NoticePlacement.values.find(_.configKey == value.trim.toLowerCase(Locale.ROOT))
