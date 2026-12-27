package com.serenity.ui.layout

import com.serenity.ui.fonts.{FontFallback, FontLoader}
import com.serenity.ui.renderer.FontSpec

/** The fonts and lines whose measurement [[TextMeasureBaseline]] pins. Every font is a bundled file, so the glyphs and
  * their metrics are the same on every host that loads them; a glyph none of them holds still falls back to the
  * system's `Dialog`, which the corpus keeps to a few combining marks.
  */
private[layout] object TextMeasureCorpus:

  final case class PinnedFont(label: String, spec: FontSpec, fallback: FontFallback)

  final case class Line(id: String, text: String)

  private val SizePt = 14f

  /** A bundled face as AWT names it, plain, as `Font.createFont` reads every file whatever its weight. */
  private def bundled(family: String, face: String): FontSpec =
    FontSpec(family, face, SizePt, bold = false, italic = false, ligatures = false, strikethrough = false)

  private def ligatured(font: FontSpec): FontSpec = font.copy(ligatures = true)

  private lazy val fallback = FontFallback(emojiFamily = FontLoader.emojiFontFamily)

  lazy val fonts: Vector[PinnedFont] =
    val courier   = bundled("Courier Prime", "Courier Prime Regular")
    val bold      = bundled("Courier Prime", "Courier Prime Bold")
    val monaspace = bundled("Monaspace Neon", "Monaspace Neon Regular")
    val inter     = bundled("Inter", "Inter Regular")
    Vector(
      PinnedFont("courier_prime", courier, fallback),
      PinnedFont("courier_prime_bold", bold, fallback),
      PinnedFont("monaspace_neon", monaspace, fallback),
      PinnedFont("monaspace_neon_ligatures", ligatured(monaspace), fallback),
      PinnedFont("inter_subset", inter, fallback),
      PinnedFont("inter_subset_ligatures", ligatured(inter), fallback)
    )

  private val Paragraph =
    "The quick brown fox jumps over the lazy dog. Typography affects every Wave and Vase; Tomorrow, " +
      "after fifteen office coffees, ffi and fl and fi join. A very long word follows: " +
      "antidisestablishmentarianism, then more words to fill the rows until the wrap points are many."

  val lines: Vector[Line] = Vector(
    Line("ascii_code", "val value = compute(input, 42) // plain ASCII code line"),
    Line("kerning_prose", "AV To Tj Wa Yo fi ffi Th: kerning pairs and ligatures"),
    Line("ligature_code", "a => b -> c // d != e === f <= g >= h && i || j"),
    Line("tabs", "\tindented\tcolumns\there"),
    Line("latin_marks", "café café naïve naïve"),
    Line("cjk", "你好，世界 こんにちは 안녕하세요"),
    Line(
      "emoji_clusters",
      "a❤️b 👍🏽 c 👨‍👩‍👧 d 🇺🇸 e 1️⃣"
    ),
    Line("paragraph", Paragraph),
    Line("zero_advance", "0000000000"),
    Line("ltr_rtl", "abc שלום def مرحبا ghi")
  )

  /** The lines whose characters the font has no glyph for, so the system's fallback measures them: only how many caret
    * stops they have is pinned, not where they are. No bundled font holds Hebrew or Arabic; the Inter subset holds
    * neither the combining marks nor CJK.
    */
  def structuralOnly(font: PinnedFont, line: Line): Boolean =
    line.id == "ltr_rtl" || (font.label.startsWith("inter_subset") && Set("latin_marks", "cjk").contains(line.id))
