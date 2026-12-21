package com.serenity.ui.theme

import com.serenity.ui.color.RenderColor

final case class TextStyle(
    isBold: Boolean = false,
    isItalic: Boolean = false,
    isUnderlined: Boolean = false,
    fontFamily: Option[String] = None,
    fontSize: Option[Float] = None,
    isStrikethrough: Boolean = false,
    isShadowed: Boolean = false
):

  def combine(other: TextStyle): TextStyle =
    TextStyle(
      isBold = other.isBold || this.isBold,
      isItalic = other.isItalic || this.isItalic,
      isUnderlined = other.isUnderlined || this.isUnderlined,
      fontFamily = other.fontFamily.orElse(this.fontFamily),
      fontSize = other.fontSize.orElse(this.fontSize),
      isStrikethrough = other.isStrikethrough || this.isStrikethrough,
      isShadowed = other.isShadowed || this.isShadowed
    )

object TextStyle:
  def normal: TextStyle     = TextStyle()
  def bold: TextStyle       = TextStyle(isBold = true)
  def italic: TextStyle     = TextStyle(isItalic = true)
  def underlined: TextStyle = TextStyle(isUnderlined = true)
  def boldItalic: TextStyle = TextStyle(isBold = true, isItalic = true)

final case class StyledText(
    content: String,
    style: TextStyle = TextStyle.normal,
    foregroundColor: RenderColor = RenderColor.White,
    backgroundColor: RenderColor = RenderColor.Black
)

object StyledText:

  /** Whether the segments' contents, concatenated, are exactly `text` -- without building the concatenation. */
  def spell(segments: List[StyledText], text: String): Boolean =
    @annotation.tailrec
    def loop(remaining: List[StyledText], offset: Int): Boolean =
      remaining match
        case Nil          => offset == text.length
        case head :: tail => text.startsWith(head.content, offset) && loop(tail, offset + head.content.length)
    loop(segments, 0)
