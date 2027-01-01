package com.serenity.config

/** Whether the words written today (#3225) count what was cut against what was written, or only what was added. */
enum WordsTodayCount(val configKey: String):
  case Net   extends WordsTodayCount("net")
  case Added extends WordsTodayCount("added")

object WordsTodayCount:

  def fromConfigKey(value: String): Option[WordsTodayCount] = values.find(_.configKey == value.trim.toLowerCase)

/** When a new writing day starts (#3225): at local midnight, or once the writer has been away for
  * `document.day_start_idle_hours`, so a session that runs past midnight stays one day.
  */
enum DayStartMode(val configKey: String):
  case Midnight extends DayStartMode("midnight")
  case Idle     extends DayStartMode("idle")

object DayStartMode:

  def fromConfigKey(value: String): Option[DayStartMode] = values.find(_.configKey == value.trim.toLowerCase)
