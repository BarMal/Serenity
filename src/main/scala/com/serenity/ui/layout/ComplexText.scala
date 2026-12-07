package com.serenity.ui.layout

/** Which characters need more than one glyph each to be laid out: the combining marks, the Hebrew, Arabic, Indic, Thai,
  * Lao, Tibetan, Myanmar, Hangul-jamo and Khmer blocks, the joiners and the bidirectional controls. The ranges are what
  * the JDK's `Font.textRequiresLayout` flags, which was measured over every character of the Basic Multilingual Plane
  * (surrogates are not flagged, and text is complex exactly when one of its characters is).
  */
object ComplexText:

  val Ranges: Vector[(Int, Int)] = Vector(
    0x0300 -> 0x036f,
    0x0590 -> 0x06ff,
    0x0900 -> 0x0e7f,
    0x0f00 -> 0x109f,
    0x1100 -> 0x11fe,
    0x1780 -> 0x17ff,
    0x200c -> 0x200d,
    0x202a -> 0x202e,
    0x206a -> 0x206f
  )

  private val FirstComplex = Ranges.foldLeft(Int.MaxValue)((first, range) => math.min(first, range._1))
  private val LastComplex  = Ranges.foldLeft(Int.MinValue)((last, range) => math.max(last, range._2))

  /** Whether the characters `[from, until)` of `chars` need more than one glyph per character to be laid out. */
  def requiresLayout(chars: Array[Char], from: Int, until: Int): Boolean =
    @annotation.tailrec
    def scan(index: Int): Boolean =
      index < until && (isComplex(chars(index)) || scan(index + 1))
    scan(from)

  private def isComplex(char: Char): Boolean =
    char >= FirstComplex && char <= LastComplex && Ranges.exists((low, high) => char >= low && char <= high)
