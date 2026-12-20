package com.serenity.testkit

import com.serenity.ui.color.RenderColor

/** The `java.awt.Color` constants the terminal specs were written against, as the same ARGB values. */
object NamedColours:
  val Red: RenderColor     = RenderColor.fromRgba(255, 0, 0)
  val Green: RenderColor   = RenderColor.fromRgba(0, 255, 0)
  val Blue: RenderColor    = RenderColor.fromRgba(0, 0, 255)
  val Yellow: RenderColor  = RenderColor.fromRgba(255, 255, 0)
  val Magenta: RenderColor = RenderColor.fromRgba(255, 0, 255)
  val Gray: RenderColor    = RenderColor.fromRgba(128, 128, 128)
