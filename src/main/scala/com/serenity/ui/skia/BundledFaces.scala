package com.serenity.ui.skia

import org.jetbrains.skia.{Data, FontMgr, Typeface}

/** One font file the application bundles, with the family and style of the face it holds. */
final private[skia] case class BundledFont(resource: String, family: String, bold: Boolean, italic: Boolean)

final private[skia] class BundledFaces(fonts: List[BundledFont], load: String => Option[Typeface]):

  private lazy val loaded: List[Typeface] = fonts.flatMap(font => load(font.resource))

  def all: List[Typeface] = loaded

  def faceOf(family: String, bold: Boolean, italic: Boolean): Option[Typeface] =
    val sameFamily = loaded.filter(_.getFamilyName.equalsIgnoreCase(family))
    sameFamily.find(face => face.isBold == bold && face.isItalic == italic).orElse(sameFamily.headOption)

  def carries(family: String): Boolean = loaded.exists(_.getFamilyName.equalsIgnoreCase(family))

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

  def readResource(resource: String): Option[Typeface] =
    Option(getClass.getResourceAsStream(resource)).flatMap { stream =>
      try
        val bytes = stream.readAllBytes()
        Option(FontMgr.Companion.getDefault().makeFromData(Data.Companion.makeFromBytes(bytes, 0, bytes.length), 0))
      catch case _: Exception => None
      finally stream.close()
    }
