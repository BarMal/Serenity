package com.serenity.ui.terminal

import java.awt.Color

import com.serenity.ui.color.RenderColor

/** Render colours as the Swing window's own AWT calls take and give them. */
object AwtColours:

  def fromAwt(color: Color): RenderColor = RenderColor.fromArgb(color.getRGB)

  extension (color: RenderColor) def toAwt: Color = new Color(color.argb, true)
