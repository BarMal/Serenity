package com.serenity.app

/** Whether the SDL window's swap waits for the display. `ui.render.skia_vsync` decides, as it does for the Swing
  * window's layer ([[SkiaVsync]]), unless the property was given on the command line. The config is read for this
  * before there is a window, so the answer travels in the property.
  */
object SdlSwapInterval:

  val Property: String = "serenity.sdl3.swap"

  def property(vsync: Boolean, properties: Map[String, String]): Option[(String, String)] =
    Option.unless(properties.get(Property).exists(_.trim.nonEmpty))(Property -> (if vsync then "1" else "0"))

  def of(properties: Map[String, String]): Int = if properties.get(Property).exists(_.trim == "1") then 1 else 0
