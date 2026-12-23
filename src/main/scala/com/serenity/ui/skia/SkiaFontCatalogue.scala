package com.serenity.ui.skia

import com.serenity.ui.fonts.{FontFamilyCatalog, FontLoader, LogicalFontFamilies}
import org.jetbrains.skia.{Font, FontHinting, FontMgr, Typeface}

/** The font families the GUI offers: the ones Skia's font manager holds, which are the ones the GUI draws with. AWT
  * lists what it sees through its own font configuration; the two disagree about a face Skia reads and AWT does not (a
  * colour emoji font), about a family AWT lists under a localized name, and about which faces are fixed-pitch.
  *
  * A family is listed once, under the name its face reports. A family that cannot draw plain Latin text is left out, as
  * it is in AWT's list, so a symbol or emoji font is never offered as the body font.
  */
object SkiaFontCatalogue:

  private val BasicText    = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"
  private val PitchProbe   = "iIlMW0.-"
  private val ProbeSize    = 12f
  private val PitchEpsilon = 0.01f

  final private case class Installed(name: String, fixedPitch: Boolean)

  val catalogue: FontFamilyCatalog =
    FontFamilyCatalog.lazily(monospace, text, text)

  private def monospace: List[String] =
    FontLoader.BundledCodeFontFamily :: installed.filter(_.fixedPitch).map(_.name)

  private def text: List[String] =
    (FontLoader.BundledProseFontFamily :: LogicalFontFamilies.SansSerif :: installed
      .filterNot(_.fixedPitch)
      .map(_.name))
      .distinctBy(_.toLowerCase)

  private lazy val installed: List[Installed] =
    val manager = FontMgr.Companion.getDefault()
    (0 until manager.getFamiliesCount).iterator
      .flatMap(index => Option(manager.makeStyleSet(index)))
      .filter(_.count() > 0)
      .flatMap(set => Option(set.getTypeface(0)))
      .filter(canDrawBasicText)
      .map(face => Installed(face.getFamilyName, isFixedPitch(face)))
      .filter(family => family.name.nonEmpty && !family.name.isBlank)
      .toList
      .distinctBy(_.name.toLowerCase)
      .sortBy(_.name)

  private def canDrawBasicText(face: Typeface): Boolean =
    BasicText.forall(char => face.getUTF32Glyph(char.toInt) != 0)

  private def isFixedPitch(face: Typeface): Boolean =
    val font = new Font(face, ProbeSize)
    try
      font.setSubpixel(true)
      font.setLinearMetrics(true)
      font.setHinting(FontHinting.NONE)
      val widths = PitchProbe.map(char => font.measureTextWidth(char.toString))
      widths.forall(width => widths.forall(other => math.abs(width - other) <= PitchEpsilon))
    finally font.close()
