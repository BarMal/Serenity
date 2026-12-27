package com.serenity.ui.skia

import org.jetbrains.skia.{Data, FontMgr, Typeface}

/** One font file the application bundles, with the family and style of the face it holds. */
final private[skia] case class BundledFont(resource: String, family: String, bold: Boolean, italic: Boolean)

/** The bundled faces, each file read the first time a face of it is wanted. Which face answers a request is decided
  * from the table, so a request reads only the file it is answered from -- or, for a file that cannot be read, the next
  * one of the family, as when every file was read up front.
  */
final private[skia] class BundledFaces(fonts: List[BundledFont], load: String => Option[Typeface]):

  final private class Entry(val font: BundledFont):
    lazy val face: Option[Typeface] = load(font.resource)

  private val entries: List[Entry] = fonts.map(Entry(_))

  def all: List[Typeface] = entries.flatMap(_.face)

  /** The family's face in the exact style, else its first face. */
  def faceOf(family: String, bold: Boolean, italic: Boolean): Option[Typeface] =
    val sameFamily = entries.filter(_.font.family.equalsIgnoreCase(family))
    sameFamily.iterator
      .filter(entry => entry.font.bold == bold && entry.font.italic == italic)
      .flatMap(_.face)
      .nextOption()
      .orElse(sameFamily.iterator.flatMap(_.face).nextOption())

  def carries(family: String): Boolean =
    entries.iterator.filter(_.font.family.equalsIgnoreCase(family)).exists(_.face.isDefined)

private[skia] object BundledFaces:

  val Fonts: List[BundledFont] = List(
    BundledFont("/fonts/MonaspaceNeonVarVF[wght,wdth,slnt].ttf", "Monaspace Neon Var", bold = false, italic = false),
    BundledFont("/fonts/MonaspaceNeon-Regular.otf", "Monaspace Neon", bold = false, italic = false),
    BundledFont("/fonts/MonaspaceNeon-Bold.otf", "Monaspace Neon", bold = true, italic = false),
    BundledFont("/fonts/MaterialIconsRound-Regular.otf", "Material Icons Round", bold = false, italic = false),
    BundledFont("/fonts/CourierPrime-Regular.ttf", "Courier Prime", bold = false, italic = false),
    BundledFont("/fonts/CourierPrime-Bold.ttf", "Courier Prime", bold = true, italic = false),
    BundledFont("/fonts/CourierPrime-Italic.ttf", "Courier Prime", bold = false, italic = true),
    BundledFont("/fonts/CourierPrime-BoldItalic.ttf", "Courier Prime", bold = true, italic = true),
    BundledFont("/fonts/NotoEmoji-Regular.ttf", "Noto Emoji", bold = false, italic = false),
    BundledFont("/fonts/NotoEmoji-Bold.ttf", "Noto Emoji", bold = true, italic = false),
    BundledFont("/fonts/NotoSans-Regular.ttf", "Noto Sans", bold = false, italic = false),
    BundledFont("/fonts/NotoSans-Bold.ttf", "Noto Sans", bold = true, italic = false),
    BundledFont("/fonts/NotoSans-Italic.ttf", "Noto Sans", bold = false, italic = true),
    BundledFont("/fonts/NotoSans-BoldItalic.ttf", "Noto Sans", bold = true, italic = true)
  )

  lazy val default: BundledFaces = BundledFaces(Fonts, readResource)

  def readResource(resource: String): Option[Typeface] =
    Option(getClass.getResourceAsStream(resource)).flatMap { stream =>
      try
        val bytes = stream.readAllBytes()
        Option(FontMgr.Companion.getDefault().makeFromData(Data.Companion.makeFromBytes(bytes, 0, bytes.length), 0))
      catch case _: Exception => None
      finally stream.close()
    }
