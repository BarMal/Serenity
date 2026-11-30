package com.serenity.ui.layout

import com.serenity.ui.fonts.AwtFontStyling
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.TextStyle

/** The font a style paints with over a base font, read as a spec: what layout measures a styled run in. */
private[serenity] object StyledSpecs:

  def of(base: FontSpec, style: TextStyle): FontSpec =
    FontSpec.fromAwt(AwtFontStyling.styledFont(base.toAwt, style))
