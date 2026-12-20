package com.serenity.ui.theme

import com.serenity.ui.color.RenderColor

/** Canonical colour hex-string formatting, kept in one place so it doesn't re-drift across config, session, and
  * document-export code (#1051, #1052).
  */
object ColorFormat:

  /** `#RRGGBB`, uppercase. When `withAlpha` is true and `color` isn't fully opaque, an uppercase alpha byte is appended
    * (`#RRGGBBAA`); a fully-opaque color is never suffixed, and `withAlpha = false` always drops the alpha channel.
    */
  def toHex(color: RenderColor, withAlpha: Boolean): String =
    val rgb = f"#${color.red}%02X${color.green}%02X${color.blue}%02X"
    if withAlpha && color.alpha != 255 then f"$rgb${color.alpha}%02X" else rgb
