package com.serenity.ui.skia

import scala.collection.immutable.BitSet

import cats.syntax.all.*

/** Which of the two layout tables a lookup is read from: they number their lookup types apart. */
private[skia] enum LayoutKind(val extension: Int):
  case Substitution extends LayoutKind(7)
  case Positioning  extends LayoutKind(9)

/** Reads lookups out of a GSUB or GPOS table, keeping what measuring printable ASCII needs: which glyphs a substitution
  * maps to which, which sequences a ligature joins, and which positions a contextual rule reads. A format or type this
  * does not know is read as [[Subtable.Unsupported]], never guessed at.
  */
private[skia] object OpenTypeLookups:

  def lookup(table: TableBytes, at: Int, kind: LayoutKind): Lookup =
    val lookupType = table.u16(at)
    Lookup(
      table.u16(at + 2),
      table.u16s(at + 6, table.u16(at + 4)).map(offset => subtable(table, at + offset, lookupType, kind))
    )

  private def subtable(table: TableBytes, at: Int, lookupType: Int, kind: LayoutKind): Subtable =
    if lookupType == kind.extension then extension(table, at, kind)
    else
      kind match
        case LayoutKind.Substitution => substitution(table, at, lookupType)
        case LayoutKind.Positioning  => positioning(table, at, lookupType)

  private def extension(table: TableBytes, at: Int, kind: LayoutKind): Subtable =
    val inner = table.u16(at + 2)
    if table.u16(at) != 1 || inner == kind.extension then Subtable.Unsupported(s"$kind extension to type $inner")
    else subtable(table, table.offset32(at, at + 4), inner, kind)

  private def substitution(table: TableBytes, at: Int, lookupType: Int): Subtable =
    lookupType match
      case 1     => single(table, at)
      case 2     => multiple(table, at)
      case 3     => alternate(table, at)
      case 4     => ligature(table, at)
      case 5     => OpenTypeContexts.context(table, at)
      case 6     => OpenTypeContexts.chained(table, at)
      case 8     => reverseSingle(table, at)
      case other => Subtable.Unsupported(s"GSUB lookup type $other")

  private def positioning(table: TableBytes, at: Int, lookupType: Int): Subtable =
    lookupType match
      case 3                 => Subtable.Cursive
      case 1 | 2 | 4 | 5 | 6 => Subtable.Positioning
      case 7                 => OpenTypeContexts.context(table, at)
      case 8                 => OpenTypeContexts.chained(table, at)
      case other             => Subtable.Unsupported(s"GPOS lookup type $other")

  private def single(table: TableBytes, at: Int): Subtable =
    table.u16(at) match
      case 1 =>
        val delta = table.i16(at + 4)
        covered(table, at, "single")(glyphs =>
          Subtable.Single(glyphs.map(glyph => glyph -> ((glyph + delta) & 0xffff)).toMap)
        )
      case 2 =>
        covered(table, at, "single")(glyphs => Subtable.Single(glyphs.zip(table.u16s(at + 6, table.u16(at + 4))).toMap))
      case _ => unknownFormat("single", table, at)

  private def multiple(table: TableBytes, at: Int): Subtable =
    if table.u16(at) != 1 then unknownFormat("multiple", table, at)
    else covered(table, at, "multiple")(Subtable.Multiple(_))

  private def alternate(table: TableBytes, at: Int): Subtable =
    if table.u16(at) != 1 then unknownFormat("alternate", table, at)
    else
      covered(table, at, "alternate") { glyphs =>
        val sets =
          table.u16s(at + 6, table.u16(at + 4)).map(offset => table.u16s(at + offset + 2, table.u16(at + offset)))
        Subtable.Alternate(glyphs.zip(sets).toMap)
      }

  private def ligature(table: TableBytes, at: Int): Subtable =
    if table.u16(at) != 1 then unknownFormat("ligature", table, at)
    else
      covered(table, at, "ligature") { glyphs =>
        Subtable.Ligature(glyphs.zip(table.u16s(at + 6, table.u16(at + 4))).flatMap { (first, setOffset) =>
          val set = at + setOffset
          table.u16s(set + 2, table.u16(set)).map { offset =>
            val ligature = set + offset
            first +: table.u16s(ligature + 4, table.u16(ligature + 2) - 1)
          }
        })
      }

  private def reverseSingle(table: TableBytes, at: Int): Subtable =
    if table.u16(at) != 1 then unknownFormat("reverse chained single", table, at)
    else
      val backtrackCount = table.u16(at + 4)
      val lookaheadAt    = at + 6 + 2 * backtrackCount
      val lookaheadCount = table.u16(lookaheadAt)
      val substitutesAt  = lookaheadAt + 2 + 2 * lookaheadCount
      val read =
        for
          glyphs    <- Coverage.at(table, at + table.u16(at + 2))
          backtrack <- table.u16s(at + 6, backtrackCount).traverse(offset => Coverage.glyphSet(table, at + offset))
          lookahead <- table
            .u16s(lookaheadAt + 2, lookaheadCount)
            .traverse(offset => Coverage.glyphSet(table, at + offset))
        yield
          val input = Slot.Glyphs(BitSet.fromSpecific(glyphs))
          Subtable.ReverseSingle(
            ContextRule(
              backtrack.reverse.map(Slot.Glyphs(_)) ++ (input +: lookahead.map(Slot.Glyphs(_))),
              Vector.empty
            ),
            glyphs.zip(table.u16s(substitutesAt + 2, table.u16(substitutesAt))).toMap
          )
      read.getOrElse(Subtable.Unsupported("reverse chained single coverage"))

  /** `read` of the glyphs the coverage table whose offset follows the format word lists. */
  private def covered(table: TableBytes, at: Int, what: String)(read: Vector[Int] => Subtable): Subtable =
    Coverage.at(table, at + table.u16(at + 2)).fold(Subtable.Unsupported(s"$what coverage"))(read)

  private def unknownFormat(what: String, table: TableBytes, at: Int): Subtable =
    Subtable.Unsupported(s"$what format ${table.u16(at)}")

/** Contextual and chained contextual subtables (GSUB 5 and 6, GPOS 7 and 8, laid out alike), read as rules whose
  * positions run in text order: a chained rule stores its backtrack nearest glyph first, so it is reversed here.
  */
private[skia] object OpenTypeContexts:

  def context(table: TableBytes, at: Int): Subtable =
    val rules = table.u16(at) match
      case 1 => contextOfGlyphs(table, at)
      case 2 => contextOfClasses(table, at)
      case 3 =>
        val count = table.u16(at + 2)
        table
          .u16s(at + 6, count)
          .traverse(offset => Coverage.glyphSet(table, at + offset))
          .map(sets =>
            Vector(ContextRule(sets.map(Slot.Glyphs(_)), nested(table, at + 6 + 2 * count, table.u16(at + 4))))
          )
      case _ => None
    rules.fold(Subtable.Unsupported(s"context format ${table.u16(at)}"))(Subtable.Contextual(_))

  def chained(table: TableBytes, at: Int): Subtable =
    val rules = table.u16(at) match
      case 1 => chainedOfGlyphs(table, at)
      case 2 => chainedOfClasses(table, at)
      case 3 => chainedOfCoverages(table, at)
      case _ => None
    rules.fold(Subtable.Unsupported(s"chained context format ${table.u16(at)}"))(Subtable.Contextual(_))

  private def contextOfGlyphs(table: TableBytes, at: Int): Option[Vector[ContextRule]] =
    Coverage.at(table, at + table.u16(at + 2)).map { glyphs =>
      glyphs.zip(table.u16s(at + 6, table.u16(at + 4))).flatMap { (first, setOffset) =>
        ruleSet(table, at, setOffset) { rule =>
          val input = table.u16s(rule + 4, inputCount(table.u16(rule)))
          ContextRule((first +: input).map(one), nested(table, rule + 4 + 2 * input.size, table.u16(rule + 2)))
        }
      }
    }

  private def contextOfClasses(table: TableBytes, at: Int): Option[Vector[ContextRule]] =
    for
      coverage <- Coverage.glyphSet(table, at + table.u16(at + 2))
      classes  <- classDef(table, at, table.u16(at + 4))
    yield table.u16s(at + 8, table.u16(at + 6)).zipWithIndex.flatMap { (setOffset, cls) =>
      ruleSet(table, at, setOffset) { rule =>
        val input = table.u16s(rule + 4, inputCount(table.u16(rule)))
        ContextRule(
          Slot.Classed(classes, cls, Some(coverage)) +: input.map(Slot.Classed(classes, _, None)),
          nested(table, rule + 4 + 2 * input.size, table.u16(rule + 2))
        )
      }
    }

  private def chainedOfGlyphs(table: TableBytes, at: Int): Option[Vector[ContextRule]] =
    Coverage.at(table, at + table.u16(at + 2)).map { glyphs =>
      glyphs.zip(table.u16s(at + 6, table.u16(at + 4))).flatMap { (first, setOffset) =>
        ruleSet(table, at, setOffset) { rule =>
          val parts = chainedParts(table, rule)
          ContextRule(
            parts.backtrack.reverse.map(one) ++ (first +: parts.input).map(one) ++ parts.lookahead.map(one),
            parts.nested
          )
        }
      }
    }

  private def chainedOfClasses(table: TableBytes, at: Int): Option[Vector[ContextRule]] =
    for
      coverage  <- Coverage.glyphSet(table, at + table.u16(at + 2))
      backtrack <- classDef(table, at, table.u16(at + 4))
      input     <- classDef(table, at, table.u16(at + 6))
      lookahead <- classDef(table, at, table.u16(at + 8))
    yield table.u16s(at + 12, table.u16(at + 10)).zipWithIndex.flatMap { (setOffset, cls) =>
      ruleSet(table, at, setOffset) { rule =>
        val parts = chainedParts(table, rule)
        ContextRule(
          parts.backtrack.reverse.map(Slot.Classed(backtrack, _, None)) ++
            (Slot.Classed(input, cls, Some(coverage)) +: parts.input.map(Slot.Classed(input, _, None))) ++
            parts.lookahead.map(Slot.Classed(lookahead, _, None)),
          parts.nested
        )
      }
    }

  private def chainedOfCoverages(table: TableBytes, at: Int): Option[Vector[ContextRule]] =
    val backtrack   = table.u16s(at + 4, table.u16(at + 2))
    val inputAt     = at + 4 + 2 * backtrack.size
    val input       = table.u16s(inputAt + 2, table.u16(inputAt))
    val lookaheadAt = inputAt + 2 + 2 * input.size
    val lookahead   = table.u16s(lookaheadAt + 2, table.u16(lookaheadAt))
    val recordsAt   = lookaheadAt + 2 + 2 * lookahead.size
    (backtrack.reverse ++ input ++ lookahead)
      .traverse(offset => Coverage.glyphSet(table, at + offset))
      .map(sets => Vector(ContextRule(sets.map(Slot.Glyphs(_)), nested(table, recordsAt + 2, table.u16(recordsAt)))))

  /** A chained rule's backtrack (nearest first, as stored), its input after the first, its lookahead, and the lookups
    * it applies.
    */
  final private case class ChainedParts(
      backtrack: Vector[Int],
      input: Vector[Int],
      lookahead: Vector[Int],
      nested: Vector[Int]
  )

  private def chainedParts(table: TableBytes, rule: Int): ChainedParts =
    val backtrack   = table.u16s(rule + 2, table.u16(rule))
    val inputAt     = rule + 2 + 2 * backtrack.size
    val input       = table.u16s(inputAt + 2, inputCount(table.u16(inputAt)))
    val lookaheadAt = inputAt + 2 + 2 * input.size
    val lookahead   = table.u16s(lookaheadAt + 2, table.u16(lookaheadAt))
    val recordsAt   = lookaheadAt + 2 + 2 * lookahead.size
    ChainedParts(backtrack, input, lookahead, nested(table, recordsAt + 2, table.u16(recordsAt)))

  /** The rules of the rule set at `setOffset` from `base`; a set at offset 0 holds none. */
  private def ruleSet(table: TableBytes, base: Int, setOffset: Int)(rule: Int => ContextRule): Vector[ContextRule] =
    if setOffset == 0 then Vector.empty
    else
      val set = base + setOffset
      table.u16s(set + 2, table.u16(set)).map(offset => rule(set + offset))

  /** A rule stores its input count with the first glyph, which its coverage gives, included. */
  private def inputCount(glyphCount: Int): Int = (glyphCount - 1).max(0)

  /** The lookup indices of `count` sequence lookup records at `at`. */
  private def nested(table: TableBytes, at: Int, count: Int): Vector[Int] =
    Vector.tabulate(count)(index => table.u16(at + 4 * index + 2))

  /** A class definition at `offset` from `base`; none at offset 0 puts every glyph in class 0. */
  private def classDef(table: TableBytes, base: Int, offset: Int): Option[ClassDef] =
    if offset == 0 then Some(ClassDef.Empty) else ClassDef.at(table, base + offset)

  private def one(glyph: Int): Slot = Slot.Glyphs(BitSet(glyph))
