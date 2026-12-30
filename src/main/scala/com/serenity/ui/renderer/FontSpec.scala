package com.serenity.ui.renderer

/** The font a [[RenderSurface]] draws text with and the renderer entry points are handed. Owned by the render seam so
  * frontends and renderers name a font without naming `java.awt` (#1812).
  *
  * A spec is the data that picks a face: family, the face's own name, size, style and the two text attributes layout
  * and drawing read. Two specs with the same data are equal, so caches key on what chooses the face and not on which
  * AWT instance happened to describe it. `faceName` is there because AWT calls a bundled bold file plain: only the face
  * name tells it from the regular file of the same family.
  *
  * Nothing here names AWT: a spec is built from a configuration or derived from another spec ([[FontDerivation]]), and
  * Skia reads only its family, weight, slant and size.
  *
  * A `measured` font is always laid out by its own letters. A surface's cells are the code font's, so evenly spaced
  * text in any other font has no grid to stand on.
  */
final case class FontSpec(
    family: String,
    faceName: String,
    sizePt: Float,
    bold: Boolean,
    italic: Boolean,
    ligatures: Boolean,
    strikethrough: Boolean,
    measured: Boolean = false
):

  def isBold: Boolean = bold

  def isItalic: Boolean = italic

  /** The same size and style in `family`, with none of the text attributes: what a named family is asked for. */
  def inFamily(family: String): FontSpec =
    copy(family = family, faceName = family, ligatures = false, strikethrough = false)

  /** A plain font of this size in `family`: what a generic family is asked for at a size. */
  def plainIn(family: String): FontSpec =
    copy(family = family, faceName = family, bold = false, italic = false, ligatures = false, strikethrough = false)

  /** This font at `size`, keeping its style. */
  def atSize(size: Float): FontSpec = copy(sizePt = size)

  /** Whether the font asks for layout of its own beyond what its family and size choose: the two text attributes a spec
    * carries are the only ones the app sets.
    */
  def carriesLayoutAttributes: Boolean = ligatures || strikethrough

  /** This font set italic. */
  def italicised: FontSpec = if italic then this else copy(italic = true)
