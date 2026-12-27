package com.serenity.ui.skia

import java.nio.charset.StandardCharsets

import org.jetbrains.skia.{Data, FontMgr, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What hand-built layout tables make of printable ASCII. A face whose tables cannot be read with certainty keeps no
  * ASCII table, and is measured by shaping: a table that is cut short, a format or lookup type the reader does not know
  * in a lookup shaping applies, rules so broad that most text would be shaped anyway, and lookups that skip over glyphs
  * printable ASCII sets in. A face that keeps its table has a trigger for every sequence its rules read past a pair.
  */
class AsciiTriggerTablesSpec extends AnyFlatSpec with Matchers:

  import AsciiTriggerTablesSpec.*

  /** Printable ASCII set in glyphs numbered as the characters are, all of one advance. */
  private val asciiGlyphs = IArray.tabulate(95)(index => ' '.toInt + index)
  private val widths      = IArray.fill(1024)(500f)

  private def derive(
    gsub: Option[Array[Byte]] = None,
    gpos: Option[Array[Byte]] = None,
    gdef: Option[Array[Byte]] = None
  ): Either[String, AsciiTriggers] =
    AsciiTriggerDerivation.fromTables(LayoutTables(gsub, gpos, gdef), asciiGlyphs, widths, ligatures = true)

  private def glyph(char: Char): Int = char.toInt

  private val ffi = TestLookup(4, 0, Vector(ligature(glyph('f'), Vector(glyph('f'), glyph('i')), 300)))

  "A face with readable tables" should "keep its table, with the sequences its rules read" in {
    derive(gsub = Some(layout("liga", Vector(ffi), active = Vector(0)))).map(_.matchesIn("office")) shouldBe Right(true)
  }

  "A face whose table is cut short" should "be refused" in {
    val whole = layout("liga", Vector(ffi), active = Vector(0))
    derive(gsub = Some(whole.take(whole.length - 4))).isLeft shouldBe true
  }

  it should "be refused when a real font's table is cut short" in {
    val noto  = typeface("NotoSans-Regular.ttf")
    val gsub  = tableOf(noto, "GSUB")
    val faces = Vector(gsub.take(gsub.length / 2), gsub.take(64), Array.emptyByteArray)
    faces.map(bytes => derive(gsub = Some(bytes)).isLeft) shouldBe Vector(true, true, true)
  }

  "A face whose table has a version the reader does not know" should "be refused" in {
    derive(gsub = Some(layout("liga", Vector(ffi), active = Vector(0), major = 2))).isLeft shouldBe true
  }

  "A face with a subtable format the reader does not know" should "be refused when shaping applies the lookup" in {
    val unknownSingle = TestLookup(1, 0, Vector(fields(3, 6, 0)))
    derive(gsub = Some(layout("liga", Vector(ffi, unknownSingle), active = Vector(0, 1)))).isLeft shouldBe true
  }

  it should "keep its table when no feature shaping applies reaches that lookup" in {
    val unknownSingle = TestLookup(1, 0, Vector(fields(3, 6, 0)))
    derive(gsub = Some(layout("liga", Vector(ffi, unknownSingle), active = Vector(0)))).map(_.patternCount) shouldBe
      Right(1)
  }

  it should "be refused for a lookup type the table cannot hold" in {
    val unknownType = TestLookup(9, 0, Vector(fields(1, 0, 0)))
    derive(gsub = Some(layout("liga", Vector(unknownType), active = Vector(0)))).isLeft shouldBe true
  }

  it should "be refused when an active lookup names a lookup the table does not have" in {
    val nestedOutOfRange = TestLookup(6, 0, Vector(chainedRule(Vector(Vector(glyph('a'))), nested = Vector(7))))
    derive(gsub = Some(layout("calt", Vector(nestedOutOfRange), active = Vector(0)))).isLeft shouldBe true
  }

  "A face whose rules would match most text" should "be refused" in {
    val everything = (' ' to '~').map(glyph).toVector
    val broad = TestLookup(8, 0, Vector(chainedRule(Vector(everything, everything, everything), nested = Vector.empty)))
    derive(gpos = Some(layout("kern", Vector(broad), active = Vector(0)))).isLeft shouldBe true
  }

  "A face whose positioning reads three characters" should "keep its table, with that sequence a trigger" in {
    val narrow =
      TestLookup(8, 0, Vector(chainedRule(Vector('T', 'o', '.').map(char => Vector(glyph(char))), Vector.empty)))
    derive(gpos = Some(layout("kern", Vector(narrow), active = Vector(0))))
      .map(found => (found.patternCount, found.matchesIn("To."), found.matchesIn("To,"))) shouldBe Right(
      (1, true, false)
    )
  }

  "A face whose multi-glyph lookups skip a glyph ASCII is set in" should "be refused" in {
    val ignoringMarks = TestLookup(4, 0x0008, ffi.subtables)
    val aIsAMark      = fields(1, 0, 12, 0, 0, 0) ++ fields(2, 1, glyph('a'), glyph('a'), 3)
    derive(
      gsub = Some(layout("liga", Vector(ignoringMarks), active = Vector(0))),
      gdef = Some(aIsAMark.toArray)
    ).isLeft shouldBe true
  }

  it should "keep its table when no glyph ASCII is set in is of a class the lookup skips" in {
    val ignoringMarks = TestLookup(4, 0x0008, ffi.subtables)
    val tildeIsABase  = fields(1, 0, 12, 0, 0, 0) ++ fields(2, 1, glyph('~'), glyph('~'), 1)
    derive(
      gsub = Some(layout("liga", Vector(ignoringMarks), active = Vector(0))),
      gdef = Some(tildeIsABase.toArray)
    ).map(_.patternCount) shouldBe Right(1)
  }

  /** `@` set in a variant of its own advance after `D`, by a contextual alternate over two characters. */
  private val atAfterD =
    Vector(
      TestLookup(6, 0, Vector(chainedRule(Vector(Vector(glyph('D')), Vector(glyph('@'))), nested = Vector(1), at = 1))),
      TestLookup(1, 0, Vector(singles(Vector(glyph('@') -> 300))))
    )

  private val anyKerning = layout("kern", Vector(TestLookup(2, 0, Vector(fields(1)))), active = Vector(0))

  "A face that swaps a glyph in context for one that kerns" should "read the swap with each neighbour" in {
    derive(gsub = Some(layout("calt", atAfterD, active = Vector(0))), gpos = Some(anyKerning))
      .map(found => (found.patternCount, Vector("D@_", "xD@", "D@", "@_", "xD", "lorem").map(found.matchesIn))) shouldBe
      Right((2, Vector(true, true, false, false, false, false)))
  }

  "A face that swaps a glyph in context for one measured alike" should "read nothing of the swap" in {
    derive(gsub = Some(layout("calt", atAfterD, active = Vector(0)))).map(_.patternCount) shouldBe Right(0)
  }

  "A face that swaps a glyph in context for one a ligature joins" should "read the swap with each neighbour" in {
    val joined = atAfterD :+ TestLookup(4, 0, Vector(ligature(300, Vector(glyph('_')), 301)))
    derive(gsub = Some(layout2("calt" -> Vector(0), "liga" -> Vector(2), joined)))
      .map(found => (found.patternCount, Vector("D@_", "D@").map(found.matchesIn))) shouldBe
      Right((2, Vector(true, false)))
  }

  "A face whose ligatures are off" should "not read the ligature features' lookups" in {
    AsciiTriggerDerivation
      .fromTables(
        LayoutTables(Some(layout("liga", Vector(ffi), active = Vector(0))), None, None),
        asciiGlyphs,
        widths,
        ligatures = false
      )
      .map(_.patternCount) shouldBe Right(0)
  }

  private def typeface(file: String): Typeface =
    val stream = Option(getClass.getResourceAsStream(s"/fonts/$file")).getOrElse(fail(s"no bundled $file"))
    try
      val bytes = stream.readAllBytes()
      FontMgr.Companion.getDefault().makeFromData(Data.Companion.makeFromBytes(bytes, 0, bytes.length), 0)
    finally stream.close()

  private def tableOf(face: Typeface, tag: String): Array[Byte] =
    Option(face.getTableData(tag)).map(_.getBytes).getOrElse(fail(s"no $tag"))

object AsciiTriggerTablesSpec:

  /** A lookup to encode: its type, flag and subtables, each subtable with offsets from its own start. */
  final case class TestLookup(lookupType: Int, flag: Int, subtables: Vector[Vector[Byte]])

  def fields(values: Int*): Vector[Byte] = values.toVector.flatMap(value => Vector((value >> 8).toByte, value.toByte))

  private def tag(name: String): Vector[Byte] = name.getBytes(StandardCharsets.US_ASCII).toVector

  /** A GSUB or GPOS table whose DFLT script turns on one feature, `feature`, made of the lookups `active`. */
  def layout(feature: String, lookups: Vector[TestLookup], active: Vector[Int], major: Int = 1): Array[Byte] =
    val scripts     = fields(1) ++ tag("DFLT") ++ fields(8) ++ fields(4, 0) ++ fields(0, 0xffff, 1, 0)
    val features    = fields(1) ++ tag(feature) ++ fields(8) ++ fields(0, active.size) ++ fields(active*)
    val scriptsAt   = 10
    val featuresAt  = scriptsAt + scripts.size
    val lookupsAt   = featuresAt + features.size
    val header      = fields(major, 0, scriptsAt, featuresAt, lookupsAt)
    val encoded     = lookups.map(lookupBytes)
    val lookupStart = encoded.scanLeft(2 + 2 * encoded.size)(_ + _.size).dropRight(1)
    (header ++ scripts ++ features ++ fields(encoded.size) ++ fields(lookupStart*) ++ encoded.flatten).toArray

  private def lookupBytes(lookup: TestLookup): Vector[Byte] =
    val starts = lookup.subtables.scanLeft(6 + 2 * lookup.subtables.size)(_ + _.size).dropRight(1)
    fields(lookup.lookupType, lookup.flag, lookup.subtables.size) ++ fields(starts*) ++ lookup.subtables.flatten

  /** A format 1 ligature subtable holding one ligature, of `first` then `rest`, set in glyph `ligature`. */
  def ligature(first: Int, rest: Vector[Int], ligature: Int): Vector[Byte] =
    fields(1, 8, 1, 14) ++ fields(1, 1, first) ++ fields(1, 4) ++ fields(ligature, rest.size + 1) ++ fields(rest*)

  /** A format 3 chained context subtable whose input positions are `inputs`, applying `nested` at position `at`. */
  def chainedRule(inputs: Vector[Vector[Int]], nested: Vector[Int], at: Int = 0): Vector[Byte] =
    val coverages  = inputs.map(glyphs => fields(1, glyphs.size) ++ fields(glyphs.sorted*))
    val headerSize = 10 + 2 * inputs.size + 4 * nested.size
    val starts     = coverages.scanLeft(headerSize)(_ + _.size).dropRight(1)
    fields(3, 0, inputs.size) ++ fields(starts*) ++ fields(0, nested.size) ++
      nested.flatMap(index => fields(at, index)) ++ coverages.flatten

  /** A format 2 single substitution subtable mapping each of `mapping`'s glyphs, which must be in order. */
  def singles(mapping: Vector[(Int, Int)]): Vector[Byte] =
    fields(2, 6 + 2 * mapping.size, mapping.size) ++ fields(mapping.map(_._2)*) ++
      fields(1, mapping.size) ++ fields(mapping.map(_._1)*)

  /** A GSUB table whose DFLT script turns on two features, each made of the lookups given with it. */
  def layout2(first: (String, Vector[Int]), second: (String, Vector[Int]), lookups: Vector[TestLookup]): Array[Byte] =
    val firstFeature  = fields(0, first._2.size) ++ fields(first._2*)
    val secondFeature = fields(0, second._2.size) ++ fields(second._2*)
    val scripts       = fields(1) ++ tag("DFLT") ++ fields(8) ++ fields(4, 0) ++ fields(0, 0xffff, 2, 0, 1)
    val features = fields(2) ++ tag(first._1) ++ fields(14) ++ tag(second._1) ++ fields(14 + firstFeature.size) ++
      firstFeature ++ secondFeature
    val scriptsAt   = 10
    val featuresAt  = scriptsAt + scripts.size
    val lookupsAt   = featuresAt + features.size
    val encoded     = lookups.map(lookupBytes)
    val lookupStart = encoded.scanLeft(2 + 2 * encoded.size)(_ + _.size).dropRight(1)
    (fields(1, 0, scriptsAt, featuresAt, lookupsAt) ++ scripts ++ features ++ fields(encoded.size) ++
      fields(lookupStart*) ++ encoded.flatten).toArray
