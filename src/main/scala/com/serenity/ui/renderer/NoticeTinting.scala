package com.serenity.ui.renderer

import com.serenity.config.NoticeTint
import com.serenity.state.models.NoticeLevel
import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.Theme

/** The colours of the notice strip's level (#2570 item 9). The hues are the theme's own: the colours its error and
  * warning text is drawn in (its backgrounds for them are pale chips, too faint to tint with), and the colour it names
  * for info. A tint mixes a hue into the panel's background; it is never allowed to take the panel's own text below a
  * readable contrast, so a strong tint on a theme with a pale hue is held back rather than hard to read.
  */
object NoticeTinting:

  private val SubtleWeight  = 0.14
  private val StrongWeight  = 0.32
  private val WeightStep    = 0.02
  private val ReadableRatio = 4.5

  def hue(theme: Theme, level: NoticeLevel): RenderColor =
    level match
      case NoticeLevel.Error   => theme.error.foreground
      case NoticeLevel.Warning => theme.warning.foreground
      case NoticeLevel.Info    => theme.info.foreground

  def background(theme: Theme, level: NoticeLevel, tint: NoticeTint): RenderColor =
    val panel = theme.panel.background
    val weight = tint match
      case NoticeTint.Off    => 0.0
      case NoticeTint.Subtle => SubtleWeight
      case NoticeTint.Strong => StrongWeight
    if weight == 0.0 then panel
    else readable(theme, hue(theme, level), panel, weight)

  private def readable(theme: Theme, hue: RenderColor, panel: RenderColor, weight: Double): RenderColor =
    val mixed = hue.mixOver(panel, weight).withAlpha(panel.alpha)
    if weight <= WeightStep || Theme.contrastRatio(theme.panel.foreground, mixed) >= ReadableRatio then mixed
    else readable(theme, hue, panel, weight - WeightStep)
