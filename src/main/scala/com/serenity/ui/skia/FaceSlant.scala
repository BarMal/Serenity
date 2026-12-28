package com.serenity.ui.skia

import org.jetbrains.skia.Typeface

/** Whether a face's own glyphs slant, which decides whether italic text has to be slanted for it. Windows calls a face
  * italic as soon as it can slant, so the bundled Monaspace, upright until its axis is moved, was drawn upright there
  * for italic text. Where a face stands on its axes is told the same everywhere.
  */
private[skia] object FaceSlant:

  private val Axes = Set("slnt", "ital")

  def of(face: Typeface): Boolean = of(face.isItalic, positionsOf(face))

  /** `positions` are where the face stands on the axes that slant it, none where it has no such axis. */
  def of(reportsItalic: Boolean, positions: List[Float]): Boolean =
    if positions.isEmpty then reportsItalic else positions.exists(_ != 0f)

  def positionsOf(face: Typeface): List[Float] =
    val moved = Option(face.getVariations).fold(Map.empty[String, Float])(_.map(v => v.getTag -> v.getValue).toMap)
    Option(face.getVariationAxes)
      .fold(Nil)(_.toList)
      .filter(axis => Axes(axis.getTag))
      .map(axis => moved.getOrElse(axis.getTag, axis.getDefaultValue))
