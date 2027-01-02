package com.serenity.ui.skia

import scala.util.Using

import com.serenity.ui.renderer.{FontSpec, FrameImage}
import org.jetbrains.skia.{Font, FontMgr, Paint, Surface, TextLine}

/** One line of text drawn by Skia onto a transparent image just big enough for it, for window furniture that would
  * otherwise ask AWT to draw text: a title bar's title.
  */
object SkiaTextRaster:

  /** `sizePx` is in device pixels: a caller at a HiDPI scale asks for its logical size times the scale. */
  final case class Style(family: String, sizePx: Float, argb: Int)

  /** `image` is as wide as the drawn text and as tall as the font's line, its baseline where the font's ascent puts it,
    * so centring the image centres the line as a label centres its text.
    */
  final case class TextImage(image: FrameImage, truncated: Boolean)

  private val Ellipsis = "\u2026"

  /** `None` when there is nothing to draw. A line wider than `maxWidthPx` is cut short and ends in an ellipsis. */
  def render(text: String, style: Style, maxWidthPx: Option[Int]): Option[TextImage] =
    renderLines(text, style, maxWidthPx, TextLine.Companion.make(_, _))

  /** A line holds its fallback font's file open until it is closed (#3426), so every one `lineOf` makes is closed here.
    */
  private[skia] def renderLines(
    text: String,
    style: Style,
    maxWidthPx: Option[Int],
    lineOf: (String, Font) => TextLine
  ): Option[TextImage] =
    Using.resource(fontFor(style)) { font =>
      val (shown, truncated) =
        fitted(text, maxWidthPx, candidate => Using.resource(lineOf(candidate, font))(_.getWidth))
      Option
        .when(shown.nonEmpty)(lineOf(shown, font))
        .flatMap(Using.resource(_)(drawn(_, font, style.argb)))
        .map(TextImage(_, truncated))
    }

  private def drawn(line: TextLine, font: Font, argb: Int): Option[FrameImage] =
    val (ascent, descent, _) = SkiaVerticalMetrics.of(font)
    val widthPx              = math.ceil(line.getWidth.toDouble).toInt
    val heightPx             = math.ceil((descent - ascent).toDouble).toInt
    Option.when(widthPx > 0 && heightPx > 0) {
      val image = FrameImage(widthPx, heightPx, opaque = false)
      Using.resources(Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx, heightPx)), new Paint()) {
        (surface, paint) =>
          paint.setColor(argb)
          val _ = surface.getCanvas.clear(0).drawTextLine(line, 0f, -ascent, paint)
          RasterFrames.copyWhole(surface, image)
      }
      image
    }

  /** `text` whole if it fits `maxWidth`, else its longest start that fits with an ellipsis after it. */
  private[skia] def fitted(text: String, maxWidth: Option[Int], widthOf: String => Float): (String, Boolean) =
    maxWidth.filter(room => widthOf(text) > room) match
      case None => (text, false)
      case Some(room) =>
        val starts = text.codePoints().toArray.scanLeft(0)((end, codePoint) => end + Character.charCount(codePoint))
        def fits(count: Int): Boolean = widthOf(text.substring(0, starts(count)) + Ellipsis) <= room
        @annotation.tailrec
        def longest(fitting: Int, failing: Int): Int =
          if failing - fitting <= 1 then fitting
          else
            val middle = (fitting + failing) / 2
            if fits(middle) then longest(middle, failing) else longest(fitting, middle)
        val count = longest(0, starts.length - 1)
        (if count == 0 && !fits(0) then "" else text.substring(0, starts(count)) + Ellipsis, true)

  /** The face `style` resolves to, by name and Skia's id for it, and the identity of Skia's default font manager, for a
    * spec to say what a render used when it went wrong (#3170).
    */
  private[ui] def faceInUse(style: Style): String =
    val face    = Using.resource(fontFor(style))(font => Option(font.getTypeface))
    val named   = face.fold("no face")(found => s"${found.getFamilyName}#${found.getUniqueId}")
    val manager = System.identityHashCode(FontMgr.Companion.getDefault())
    s"face=$named fontMgr=#$manager"

  private def fontFor(style: Style): Font =
    SkiaTypefaces.fontFor(
      FontSpec(
        style.family,
        style.family,
        style.sizePx,
        bold = false,
        italic = false,
        ligatures = false,
        strikethrough = false
      )
    )
