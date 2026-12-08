package com.serenity.ui.terminal

import java.awt.Font

import com.serenity.ui.fonts.LogicalFontFamilies

/** The font the Markdown preview window draws its text with: a plain sans-serif logical font at 14 points. */
object PreviewWindowFont:

  val Plain: Font = new Font(LogicalFontFamilies.SansSerif, Font.PLAIN, 14).deriveFont(14f)
