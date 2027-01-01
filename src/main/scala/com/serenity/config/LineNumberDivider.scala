package com.serenity.config

/** What separates the line numbers from the text. Its column is reserved whichever is chosen, so nothing moves. */
enum LineNumberDivider(val configKey: String):
  case Absent   extends LineNumberDivider("none")
  case Hairline extends LineNumberDivider("hairline")
  case Stripe   extends LineNumberDivider("stripe")

object LineNumberDivider:
  val Default: LineNumberDivider = Absent

  def fromConfigKey(value: String): Option[LineNumberDivider] =
    values.find(_.configKey.equalsIgnoreCase(value.trim))
