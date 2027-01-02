package com.serenity.ui.layout

import com.serenity.state.models.TextVisualLine
import com.serenity.ui.fonts.{FontDerivation, LogicalFontFamilies}
import com.serenity.ui.renderer.FontSpec
import org.jetbrains.skia.shaper.ShapingOptions
import org.jetbrains.skia.{FontFeature, TextLine}
import org.scalatest.Assertion
import org.scalatest.matchers.should.Matchers

/** What a row of emoji or CJK text must measure, checked against Skia's own shaper rather than AWT's per-row
  * measurement ([[LegacyLineMeasurement]]), which sized and cut the fallback fonts' glyphs differently.
  */
trait SkiaRowOracle:
  self: Matchers =>

  protected def skiaFaces: com.serenity.ui.skia.SkiaFontCache = com.serenity.testkit.TestMeasure.faces

  /** The width Skia's own shaper gives `text` in `font`: an oracle that is neither AWT nor the measurer under test, in
    * the faces the measurer lays out with (a logical family such as `SansSerif` can resolve to another physical font in
    * another font cache: a row measured in Inter and checked in IPAGothic came 3.4 px apart).
    */
  protected def skiaWidthOf(text: String, font: FontSpec): Option[Float] =
    Some(stretchesOf(text).map { (stretch, isEmoji) =>
      lineWidthOf(stretch, if isEmoji then FontDerivation.fallback(font, "Noto Emoji") else font)
    }.sum)

  /** `text` cut where it goes into and out of emoji, which are set in the bundled emoji face and not in the one Skia's
    * shaper would choose: that one may lack the joiner of a joined emoji, and measures it as so many empty boxes.
    */
  private def stretchesOf(text: String): Vector[(String, Boolean)] =
    val bounds = graphemeBoundaries(text).toVector.sorted
    bounds.zip(bounds.drop(1)).map(text.substring(_, _)).foldLeft(Vector.empty[(String, Boolean)]) { (cut, cluster) =>
      cut.lastOption match
        case Some((before, kind)) if kind == isEmojiCluster(cluster) => cut.dropRight(1) :+ ((before + cluster, kind))
        case _                                                       => cut :+ ((cluster, isEmojiCluster(cluster)))
    }

  private def isEmojiCluster(cluster: String): Boolean =
    val first = cluster.codePointAt(0)
    Character.isEmojiPresentation(first) || cluster.contains("\ufe0f") ||
    (Character.isExtendedPictographic(first) && cluster.contains("\u200d"))

  private def lineWidthOf(text: String, font: FontSpec): Float =
    val skiaFace = skiaFaces.faceFor(font)
    val options =
      if skiaFace.ligatures then ShapingOptions.Companion.getDEFAULT()
      else
        ShapingOptions.Companion
          .getDEFAULT()
          .withFeatures(Array("liga", "clig", "calt").map(new FontFeature(_, false)))
    val line = TextLine.Companion.make(text, skiaFace.font, options)
    try line.getWidth
    finally line.close()

  /** How many glyphs Skia's own shaper gives `text` in `font`'s face, with the ligature features on or off: where a
    * ligature forms, fewer with them on.
    */
  protected def skiaGlyphCount(text: String, font: FontSpec, ligatures: Boolean): Int =
    val options =
      if ligatures then ShapingOptions.Companion.getDEFAULT()
      else
        ShapingOptions.Companion
          .getDEFAULT()
          .withFeatures(Array("liga", "clig", "calt").map(new FontFeature(_, false)))
    val line = TextLine.Companion.make(text, skiaFaces.faceFor(font).font, options)
    try line.getGlyphs.length
    finally line.close()

  /** Emoji and CJK take their glyphs from fallback fonts that AWT's per-row measurement sized and cut differently, so
    * their rows are checked against Skia and the AWT oracle stays for every other line.
    */
  protected def fallsBackInSkia(line: String): Boolean =
    line.exists(char =>
      Character.isSurrogate(char) || Set(
        Character.UnicodeScript.HAN,
        Character.UnicodeScript.HIRAGANA,
        Character.UnicodeScript.KATAKANA
      ).contains(Character.UnicodeScript.of(char))
    )

  protected val SkiaWidthTolerancePx = 1.0f

  protected def isWideCluster(cluster: String): Boolean =
    cluster.codePoints().anyMatch(codePoint => Character.isEmojiPresentation(codePoint)) ||
      cluster.exists(char =>
        Set(Character.UnicodeScript.HAN, Character.UnicodeScript.HIRAGANA, Character.UnicodeScript.KATAKANA)
          .contains(Character.UnicodeScript.of(char))
      )

  /** A row of a monospaced code line sets each wide cluster (an emoji sequence, a CJK character) on exactly two cells
    * of the font's advance, as the terminal does ([[WideCells]]), whichever font draws its glyph; so the row's own
    * shaped width is not what is compared, but the caret distance across every wide cluster is.
    */
  protected def assertWideClustersTakeTwoCells(row: TextVisualLine, line: String, font: FontSpec): Assertion =
    val twoCells = 2 * skiaWidthOf("M", font).getOrElse(0.0f)
    val breaks   = java.text.BreakIterator.getCharacterInstance
    breaks.setText(row.text)
    val bounds =
      Iterator.iterate(breaks.first())(_ => breaks.next()).takeWhile(_ != java.text.BreakIterator.DONE).toVector
    val xOfOffset = row.caretStops.map(stop => stop.column - row.startColumn -> stop.xPx).toMap
    bounds.zip(bounds.drop(1)).foreach { (from, until) =>
      if isWideCluster(row.text.substring(from, until)) then
        xOfOffset.get(from).zip(xOfOffset.get(until)).foreach((start, end) => (end - start) shouldBe twoCells +- 0.01f)
    }
    succeed

  protected def assertSkiaRows(rows: Vector[TextVisualLine], line: String, widthPx: Int, font: FontSpec): Assertion =
    rows.map(_.text).mkString shouldBe line
    val boundaries = graphemeBoundaries(line)
    // A tab is a cell of the layout's own, which a shaped line has no notion of, so rows holding one are not compared.
    rows
      .filter(row =>
        boundaries.contains(row.startColumn) && boundaries.contains(row.endColumn) && !row.text.contains('\t')
      )
      .foreach { row =>
        withClue(s"row '${row.text}' of $font at $widthPx px: ") {
          if font.family == LogicalFontFamilies.Monospaced then assertWideClustersTakeTwoCells(row, line, font)
          else skiaWidthOf(row.text, font).foreach(expected => row.widthPx shouldBe expected +- SkiaWidthTolerancePx)
          if widthPx >= 40 then row.widthPx should be <= widthPx + SkiaWidthTolerancePx
        }
      }
    succeed

  /** A row too narrow for an emoji sequence is cut inside it, so it holds half a cluster; shaped alone such text is not
    * what the row was measured as, which is why only rows that start and end on a grapheme boundary are compared.
    */
  protected def graphemeBoundaries(line: String): Set[Int] =
    val breaks = java.text.BreakIterator.getCharacterInstance
    breaks.setText(line)
    Iterator.iterate(breaks.first())(_ => breaks.next()).takeWhile(_ != java.text.BreakIterator.DONE).toSet

  protected def assertSkiaCarets(carets: Vector[Float], line: String, font: FontSpec): Assertion =
    carets.length shouldBe line.length + 1
    carets.headOption shouldBe Some(0.0f)
    carets.zip(carets.drop(1)).foreach((from, to) => to should be >= from)
    skiaWidthOf(line, font).foreach(expected =>
      carets.lastOption.getOrElse(0.0f) shouldBe expected +- SkiaWidthTolerancePx
    )
    succeed
