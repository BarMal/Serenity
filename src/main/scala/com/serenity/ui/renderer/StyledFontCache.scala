package com.serenity.ui.renderer

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong

import com.serenity.ui.fonts.{AwtFontStyling, FontFallback}
import com.serenity.ui.theme.TextStyle

/** The font each `(base font, style)` pair paints with, derived once and handed back by identity afterwards.
  *
  * Deriving per run rebuilt the same handful of fonts every frame. Keys are values (`FontSpec` and `TextStyle` compare
  * structurally), so a changed base font simply misses and nothing here goes stale; the size bounds only stop a long
  * session of ever-different styles from growing the maps without limit.
  */
final class StyledFontCache(maxBaseFonts: Int = 16, maxStylesPerBaseFont: Int = 128):
  import StyledFontCache.*

  private val fonts   = new ConcurrentHashMap[FontSpec, ConcurrentHashMap[TextStyle, FontSpec]]()
  private val derived = new AtomicLong(0)

  /** How many fonts were derived, as opposed to served from the cache or taken as the base itself. */
  def derivations: Long = derived.get()

  def specFor(base: FontSpec, style: TextStyle): FontSpec =
    if leavesBaseUntouched(base, style) then base
    else
      if fonts.size >= maxBaseFonts && !fonts.containsKey(base) then fonts.clear()
      val styles = fonts.computeIfAbsent(base, _ => new ConcurrentHashMap[TextStyle, FontSpec]())
      if styles.size >= maxStylesPerBaseFont && !styles.containsKey(style) then styles.clear()
      styles.computeIfAbsent(
        style,
        _ =>
          val _ = derived.incrementAndGet()
          FontSpec.fromAwt(AwtFontStyling.styledFont(base.toAwt, style))
      )

  private val fallbacks = new ConcurrentHashMap[(FontSpec, String, Boolean), FontSpec]()

  /** `family` at `styled`'s style, size and ligature setting, or with ligatures on whatever `styled`'s are when
    * `ligaturesOn`: that is what makes the JDK join a flag, a skin tone or a tag sequence into one glyph.
    */
  def fallbackSpecFor(styled: FontSpec, family: String, ligaturesOn: Boolean = false): FontSpec =
    if fallbacks.size >= maxBaseFonts * maxStylesPerBaseFont then fallbacks.clear()
    fallbacks.computeIfAbsent(
      (styled, family, ligaturesOn),
      _ => FontFallback.matchingSpec(styled, family, ligaturesOn)
    )

object StyledFontCache:

  private val Normal = TextStyle.normal

  /** A plain style over a plain base font is the base font itself. */
  private def leavesBaseUntouched(base: FontSpec, style: TextStyle): Boolean =
    style == Normal && !base.bold && !base.italic && base.sizePt >= 1.0f
