package com.serenity.ui.skia

import com.serenity.ui.skia.FontFamilyRecord.Offered
import org.jetbrains.skia.{Font, FontHinting, FontMgr, Typeface}

/** The machine's font families. Naming them is cheap; classifying one opens its font file, which then stays mapped. */
private[skia] trait InstalledFonts:
  def names: List[String]

  /** The family at `index` of `names`. */
  def classify(index: Int): Option[Offered]

  /** `known` brought up to the families installed now, opening only those it lacks. */
  final def recorded(known: FontFamilyRecord): FontFamilyRecord =
    val listed = names
    known.updated(listed)(name => classify(listed.indexOf(name)))

private[skia] object SkiaInstalledFonts extends InstalledFonts:

  private val BasicText    = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"
  private val PitchProbe   = "iIlMW0.-"
  private val ProbeSize    = 12f
  private val PitchEpsilon = 0.01f

  def names: List[String] =
    val manager = FontMgr.Companion.getDefault()
    (0 until manager.getFamiliesCount).toList.map(manager.getFamilyName)

  /** `None` for a family that cannot draw plain Latin text. */
  def classify(index: Int): Option[Offered] =
    Option(FontMgr.Companion.getDefault().makeStyleSet(index))
      .filter(_.count() > 0)
      .flatMap(set => Option(set.getTypeface(0)))
      .filter(canDrawBasicText)
      .map(face => Offered(face.getFamilyName, isFixedPitch(face)))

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
