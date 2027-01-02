package com.serenity.config

import java.util.Locale

import com.serenity.ui.animation.MotionLevel

/** How much of Serenity moves, or that the operating system is to say. */
enum MotionSetting(val configKey: String):
  case System  extends MotionSetting("system")
  case Full    extends MotionSetting("full")
  case Reduced extends MotionSetting("reduced")
  case Off     extends MotionSetting("off")

  /** The level this comes to. The system is looked at only when it is the one to say. */
  def level(systemReduces: => Boolean): MotionLevel =
    this match
      case System  => if systemReduces then MotionLevel.Reduced else MotionLevel.Full
      case Full    => MotionLevel.Full
      case Reduced => MotionLevel.Reduced
      case Off     => MotionLevel.Off

object MotionSetting:

  def fromConfigKey(value: String): Option[MotionSetting] =
    MotionSetting.values.find(_.configKey == value.trim.toLowerCase(Locale.ROOT))
