package com.serenity.config

import java.util.Locale

/** How strongly the notice strip's background carries the colour of its level (#2570 item 9). */
enum NoticeTint(val configKey: String):
  case Off    extends NoticeTint("off")
  case Subtle extends NoticeTint("subtle")
  case Strong extends NoticeTint("strong")

object NoticeTint:

  def fromConfigKey(value: String): Option[NoticeTint] =
    NoticeTint.values.find(_.configKey == value.trim.toLowerCase(Locale.ROOT))
