package com.serenity.ui.skia

import java.nio.charset.StandardCharsets

import scala.collection.immutable.BitSet

/** Big-endian reads of one OpenType table. A read past the table's end throws, which [[OpenTypeLayout]] turns into a
  * refusal of the whole face: a table cut short is not read in part.
  */
final private[skia] class TableBytes(bytes: IArray[Byte]):
  def u8(at: Int): Int     = bytes(at) & 0xff
  def u16(at: Int): Int    = (u8(at) << 8) | u8(at + 1)
  def i16(at: Int): Int    = u16(at).toShort.toInt
  def u32(at: Int): Long   = (u16(at).toLong << 16) | u16(at + 2).toLong
  def tag(at: Int): String = new String(Array.tabulate(4)(index => bytes(at + index)), StandardCharsets.US_ASCII)

  def u16s(at: Int, count: Int): Vector[Int] = Vector.tabulate(count)(index => u16(at + 2 * index))

  /** The 32-bit offset at `at`, added to `base`; one past any table's end when it would not fit an Int. */
  def offset32(base: Int, at: Int): Int =
    val target = base.toLong + u32(at)
    if target > Int.MaxValue then Int.MaxValue else target.toInt

/** The glyphs one position of a contextual rule accepts. */
private[skia] enum Slot:
  case Glyphs(glyphs: BitSet)

  /** The glyphs `classes` puts in class `cls`, and, for a rule's first input, only those `within` its coverage. */
  case Classed(classes: ClassDef, cls: Int, within: Option[BitSet])

  def accepts(glyph: Int): Boolean =
    this match
      case Glyphs(glyphs)                => glyphs.contains(glyph)
      case Classed(classes, cls, within) => classes.classOf(glyph) == cls && within.forall(_.contains(glyph))

/** One rule of a contextual lookup: its positions in text order (backtrack, input, lookahead), and the lookups it
  * applies to its input.
  */
final private[skia] case class ContextRule(slots: Vector[Slot], nested: Vector[Int])

/** What a lookup subtable does, as far as measuring printable ASCII needs to know. */
private[skia] enum Subtable:
  case Single(mapping: Map[Int, Int])

  /** GSUB type 2, by the glyphs it splits. */
  case Multiple(glyphs: Vector[Int])
  case Alternate(mapping: Map[Int, Vector[Int]])

  /** Each ligature's components, first glyph first. */
  case Ligature(sequences: Vector[Vector[Int]])
  case Contextual(rules: Vector[ContextRule])

  /** GSUB type 8: `mapping` applied to the glyph at the rule's input. */
  case ReverseSingle(rule: ContextRule, mapping: Map[Int, Int])

  /** GPOS cursive attachment, which chains each glyph's advance to the next's. */
  case Cursive

  /** Any other positioning, which moves glyphs by themselves or in pairs. */
  case Positioning
  case Unsupported(reason: String)

final private[skia] case class Lookup(flag: Int, subtables: Vector[Subtable])

final private[skia] case class Feature(tag: String, lookups: Vector[Int])

/** A language system's features, by index into the feature list, and its required feature if it has one. */
final private[skia] case class LangSys(required: Option[Int], features: Vector[Int])

/** A feature-variation substitution: under some axis values the feature at `featureIndex` reads `lookups` instead. */
final private[skia] case class FeatureSubstitution(featureIndex: Int, lookups: Vector[Int])

/** What a GSUB or GPOS table holds for the scripts printable ASCII is shaped in (`DFLT` and `latn`). */
final private[skia] case class LayoutTable(
    features: Vector[Feature],
    languages: Vector[LangSys],
    variations: Vector[FeatureSubstitution],
    lookups: Vector[Lookup]
)

final private[skia] case class ClassRange(first: Int, last: Int, cls: Int)

/** A class definition, as ranges sorted by glyph that do not overlap; a glyph in none is in class 0. */
final private[skia] case class ClassDef(ranges: Vector[ClassRange]):

  def classOf(glyph: Int): Int =
    @annotation.tailrec
    def search(low: Int, high: Int): Int =
      if low > high then 0
      else
        val middle = (low + high) >>> 1
        val range  = ranges(middle)
        if glyph < range.first then search(low, middle - 1)
        else if glyph > range.last then search(middle + 1, high)
        else range.cls
    search(0, ranges.size - 1)

private[skia] object ClassDef:

  val Empty: ClassDef = ClassDef(Vector.empty)

  /** The class definition at `at`, or None for a format this does not know or ranges out of order. */
  def at(table: TableBytes, at: Int): Option[ClassDef] =
    val ranges = table.u16(at) match
      case 1 =>
        val start = table.u16(at + 2)
        Some(
          table
            .u16s(at + 6, table.u16(at + 4))
            .zipWithIndex
            .collect { case (cls, index) if cls != 0 => ClassRange(start + index, start + index, cls) }
        )
      case 2 =>
        Some(Vector.tabulate(table.u16(at + 2)) { index =>
          val record = at + 4 + 6 * index
          ClassRange(table.u16(record), table.u16(record + 2), table.u16(record + 4))
        })
      case _ => None
    ranges.filter(inOrder).map(ClassDef(_))

  private def inOrder(ranges: Vector[ClassRange]): Boolean =
    ranges.forall(range => range.first <= range.last) &&
      ranges.zip(ranges.drop(1)).forall((before, after) => before.last < after.first)

private[skia] object Coverage:

  /** The glyphs a coverage table lists, in coverage-index order, or None for a format this does not know or ranges
    * whose coverage indices do not run on from each other.
    */
  def at(table: TableBytes, at: Int): Option[Vector[Int]] =
    table.u16(at) match
      case 1 => Some(table.u16s(at + 4, table.u16(at + 2)))
      case 2 =>
        val ranges = Vector.tabulate(table.u16(at + 2)) { index =>
          val record = at + 4 + 6 * index
          (table.u16(record), table.u16(record + 2), table.u16(record + 4))
        }
        val sizes = ranges.map((first, last, _) => last - first + 1)
        val runOn = ranges.map(_._3) == sizes.scanLeft(0)(_ + _).dropRight(1)
        Option.when(sizes.forall(_ > 0) && sizes.sum <= GlyphIds && runOn)(
          ranges.flatMap((first, last, _) => first to last)
        )
      case _ => None

  def glyphSet(table: TableBytes, at: Int): Option[BitSet] = Coverage.at(table, at).map(BitSet.fromSpecific)

  private val GlyphIds = 65536
