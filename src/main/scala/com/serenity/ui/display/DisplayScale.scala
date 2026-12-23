package com.serenity.ui.display

object DisplayScale:

  final case class DeviceScale(x: Double, y: Double)

  val One: DeviceScale = DeviceScale(1.0, 1.0)
