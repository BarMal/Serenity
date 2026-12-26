package com.serenity.ui.skia

import cats.syntax.all.*
import org.jetbrains.skia.{Font, FontHinting, Typeface}

/** A face's GSUB, GPOS and GDEF tables as bytes, each absent when the face has none. */
final private[skia] case class LayoutTables(
    gsub: Option[Array[Byte]],
    gpos: Option[Array[Byte]],
    gdef: Option[Array[Byte]]
)

/** Finds the sequences of printable ASCII a face's shaping reads across three or more characters, where an ASCII table
  * read off pairs of characters would measure it wrongly: ligatures of three or more characters, contextual
  * substitutions over three or more positions that change a glyph's advance or join or split glyphs, contextual
  * positioning over three or more positions, and a glyph swapped in context for one measured otherwise, with the
  * characters either side of its rule. A face whose tables cannot be read with certainty, or whose sequences would
  * match most text, is refused (Left), and keeps no table.
  */
private[skia] object AsciiTriggerDerivation:

  /** The features HarfBuzz turns on for horizontal left-to-right text: harfbuzz `src/hb-ot-shape.cc`, `common_features`
    * (lines 313-322) and `horizontal_features` (326-335), less the three [[LigatureFeatures]], with `rvrn`, `ltra`,
    * `ltrm` and `rand`, which `hb_ot_shape_collect_features` adds.
    */
  private val DefaultFeatures =
    Set("abvm", "blwm", "ccmp", "locl", "mark", "mkmk", "rlig", "rvrn", "ltra", "ltrm", "rand", "kern", "curs") ++
      Set("dist", "rclt")

  /** What a spec without ligatures turns off ([[ShapingFeatures]]). */
  private val LigatureFeatures = Set("liga", "clig", "calt")

  /** The most often, on average per position of uniformly random printable ASCII, a face's triggers may start. Past it
    * most paragraphs would be shaped anyway, so the table would cost a read and save little; and patterns that broad
    * come from rules over whole classes of glyphs ("every other glyph"), where reading each position as every character
    * it might be is too coarse a reading to trust. Every bundled face is far below it (Material Icons Round, the
    * highest, about 0.0001); Inter with ligatures, whose contextual alternates swap punctuation for case forms that
    * kern otherwise around capitals and figures, is far above it (about 0.4).
    */
  val BroadestTriggers = 0.05

  /** GDEF glyph classes a lookup flag can skip: base glyphs, ligatures, and marks (by the mark flags). */
  private val BaseClass     = 1
  private val LigatureClass = 2
  private val MarkClass     = 3

  def ofTypeface(typeface: Typeface, ligatures: Boolean): Either[String, AsciiTriggers] =
    fromTables(
      LayoutTables(tableOf(typeface, "GSUB"), tableOf(typeface, "GPOS"), tableOf(typeface, "GDEF")),
      asciiGlyphsOf(typeface),
      widthsOf(typeface),
      ligatures
    )

  /** The triggers of a face whose tables are `tables`, that sets printable ASCII in `asciiGlyphs` (from `' '`) and
    * whose glyphs advance by `widths`, by glyph id.
    */
  def fromTables(
    tables: LayoutTables,
    asciiGlyphs: IArray[Int],
    widths: IArray[Float],
    ligatures: Boolean
  ): Either[String, AsciiTriggers] =
    val features = if ligatures then DefaultFeatures ++ LigatureFeatures else DefaultFeatures
    for
      gsub          <- tables.gsub.traverse(OpenTypeLayout.read(_, LayoutKind.Substitution))
      gpos          <- tables.gpos.traverse(OpenTypeLayout.read(_, LayoutKind.Positioning))
      glyphClasses  <- tables.gdef.fold(Either.right[String, ClassDef](ClassDef.Empty))(OpenTypeLayout.glyphClasses)
      substitutions <- gsub.traverse(applied(_, features))
      positionings  <- gpos.traverse(applied(_, features))
      both  = substitutions.toVector ++ positionings.toVector
      reach = AsciiReach.of(asciiGlyphs, substitutions.toVector.flatMap(_.subtables))
      _ <- both.traverse(readable)
      _ <- both.traverse(skipsNothing(_, glyphClasses, reach))
      positioned = positionings.exists(_.indices.nonEmpty)
      triggers = AsciiTriggers.of(
        substitutions.toVector.flatMap(substitutionPatterns(_, reach, widths, positioned)) ++
          positionings.toVector.flatMap(positioningPatterns(_, reach))
      )
      _ <- Either.cond(triggers.density <= BroadestTriggers, (), s"triggers too broad: ${triggers.density}")
    yield triggers

  /** The lookups of `table` that shaping applies, by index. */
  final private case class Applied(table: LayoutTable, indices: Set[Int]):
    def lookups: Vector[(Int, Lookup)] = indices.toVector.sorted.map(index => index -> table.lookups(index))
    def subtables: Vector[Subtable]    = lookups.flatMap(_._2.subtables)

  private def applied(table: LayoutTable, features: Set[String]): Either[String, Applied] =
    OpenTypeLayout.appliedLookups(table, features).map(Applied(table, _))

  private def readable(applied: Applied): Either[String, Unit] =
    applied.lookups
      .flatMap((index, lookup) => lookup.subtables.map(index -> _))
      .collectFirst {
        case (index, Subtable.Unsupported(reason)) => s"lookup $index: $reason"
        case (index, Subtable.Cursive)             => s"lookup $index chains advances by cursive attachment"
      }
      .toLeft(())

  /** A lookup that skips a glyph ASCII can be set in reads a context wider than its rule: a pair would span three
    * characters. Lookups that act on one glyph at a time skip nothing that matters.
    */
  private def skipsNothing(applied: Applied, glyphClasses: ClassDef, reach: AsciiReach): Either[String, Unit] =
    applied.lookups.view
      .filter((_, lookup) => lookup.subtables.exists(spansGlyphs))
      .flatMap { (index, lookup) =>
        val skipped = skippedClasses(lookup.flag)
        reach.glyphs
          .find(glyph => skipped(glyphClasses.classOf(glyph)))
          .map(glyph => s"lookup $index skips glyph $glyph")
      }
      .headOption
      .toLeft(())

  private def spansGlyphs(subtable: Subtable): Boolean =
    subtable match
      case Subtable.Single(_) | Subtable.Alternate(_) | Subtable.Multiple(_) => false
      case _                                                                 => true

  private def skippedClasses(flag: Int): Set[Int] =
    Set(
      Option.when((flag & 0x0002) != 0)(BaseClass),
      Option.when((flag & 0x0004) != 0)(LigatureClass),
      Option.when((flag & (0x0008 | 0x0010 | 0xff00)) != 0)(MarkClass)
    ).flatten

  private def substitutionPatterns(
    applied: Applied,
    reach: AsciiReach,
    widths: IArray[Float],
    positioned: Boolean
  ): Vector[Vector[AsciiCharSet]] =
    val resizes  = Resizing(reach, widths)
    val changing = throughContexts(applied, applied.lookups.filter(_._2.subtables.exists(resizes.changes)))
    val swaps    = Swaps(reach, if positioned then _ => true else measuredApart(applied, resizes, changing))
    val swapping = throughContexts(applied, applied.lookups.filter(_._2.subtables.exists(swaps.changes)))
    applied.subtables.flatMap {
      case Subtable.Ligature(sequences) =>
        sequences.filter(_.size >= 3).flatMap(sequence => wide(sequence.map(reach.charsOf)))
      case Subtable.Contextual(rules) =>
        rules.filter(_.nested.exists(changing)).flatMap(rule => slotsPattern(rule.slots, reach)) ++
          rules.filter(_.nested.exists(swapping)).flatMap(rule => withNeighbours(rule.slots, reach))
      case Subtable.ReverseSingle(rule, mapping) =>
        (if resizes.any(mapping.toVector) then slotsPattern(rule.slots, reach).toVector else Vector.empty) ++
          (if swaps.any(mapping.toVector) then withNeighbours(rule.slots, reach) else Vector.empty)
      case _ => Vector.empty
    }

  private def positioningPatterns(applied: Applied, reach: AsciiReach): Vector[Vector[AsciiCharSet]] =
    applied.subtables.flatMap {
      case Subtable.Contextual(rules) => rules.flatMap(rule => slotsPattern(rule.slots, reach))
      case _                          => Vector.empty
    }

  /** The applied lookups among `direct`, and every contextual lookup that applies one of them, however deep. */
  private def throughContexts(applied: Applied, direct: Vector[(Int, Lookup)]): Set[Int] =
    val contextual = applied.lookups.map { (index, lookup) =>
      index -> lookup.subtables.flatMap {
        case Subtable.Contextual(rules) => rules.flatMap(_.nested)
        case _                          => Vector.empty
      }.toSet
    }
    @annotation.tailrec
    def close(found: Set[Int]): Set[Int] =
      val grown = found ++ contextual.collect { case (index, nested) if nested.exists(found) => index }
      if grown == found then found else close(grown)
    close(direct.map(_._1).toSet)

  /** Whether a glyph a substitution in context sets may be measured otherwise than the glyph it replaced, in a face
    * without positioning: when it, or a glyph later substitutions make of it, is joined by a ligature, split, resized,
    * or read by a rule that changes what is measured.
    */
  private def measuredApart(applied: Applied, resizes: Resizing, changing: Set[Int]): Int => Boolean =
    val subtables = applied.subtables
    val joined = subtables.flatMap {
      case Subtable.Ligature(sequences)       => sequences.flatten
      case Subtable.Multiple(glyphs)          => glyphs
      case Subtable.Single(mapping)           => resizes.sources(mapping.toVector)
      case Subtable.Alternate(mapping)        => resizes.sources(AsciiReach.pairs(mapping))
      case Subtable.ReverseSingle(_, mapping) => resizes.sources(mapping.toVector)
      case _                                  => Vector.empty
    }.toSet
    val readBy = applied.lookups
      .flatMap(_._2.subtables)
      .collect { case Subtable.Contextual(rules) => rules.filter(_.nested.exists(changing)).flatMap(_.slots) }
      .flatten
    val successors                 = AsciiReach.edges(subtables).groupMap(_._1)(_._2)
    def apart(glyph: Int): Boolean = joined(glyph) || readBy.exists(_.accepts(glyph))
    @annotation.tailrec
    def anyApart(frontier: Set[Int], seen: Set[Int]): Boolean =
      frontier.nonEmpty && (frontier.exists(apart) || {
        val next = frontier.flatMap(successors.getOrElse(_, Vector.empty)) -- seen
        anyApart(next, seen ++ next)
      })
    glyph => anyApart(Set(glyph), Set(glyph))

  private def slotsPattern(slots: Vector[Slot], reach: AsciiReach): Option[Vector[AsciiCharSet]] =
    if slots.size < 3 then None else wide(slots.map(reach.charsOf))

  private def wide(sets: Vector[AsciiCharSet]): Option[Vector[AsciiCharSet]] =
    Option.when(sets.size >= 3 && sets.forall(set => !set.isEmpty))(sets)

  /** Whether substitutions give a glyph ASCII can be set in a glyph of another advance. */
  final private case class Resizing(reach: AsciiReach, widths: IArray[Float]):

    def any(mapping: Vector[(Int, Int)]): Boolean =
      mapping.exists((from, to) => reach.contains(from) && resized(from, to))

    def sources(mapping: Vector[(Int, Int)]): Vector[Int] = mapping.collect {
      case (from, to) if resized(from, to) => from
    }

    private def resized(from: Int, to: Int): Boolean =
      widths.lift(from).forall(width => !widths.lift(to).contains(width))

    def changes(subtable: Subtable): Boolean =
      subtable match
        case Subtable.Multiple(_) | Subtable.Ligature(_) => true
        case Subtable.Single(mapping)                    => any(mapping.toVector)
        case Subtable.Alternate(mapping)                 => any(AsciiReach.pairs(mapping))
        case Subtable.ReverseSingle(_, mapping)          => any(mapping.toVector)
        case Subtable.Contextual(_)                      => false
        case Subtable.Positioning | Subtable.Cursive     => true
        case Subtable.Unsupported(_)                     => true

  /** Whether substitutions set a glyph ASCII can be set in in another glyph that is `measuredApart` from it: in a
    * context, that changes how the pair it makes with each neighbour measures, which the pair shaped alone does not
    * show.
    */
  final private case class Swaps(reach: AsciiReach, measuredApart: Int => Boolean):

    def any(mapping: Vector[(Int, Int)]): Boolean =
      mapping.exists((from, to) => from != to && reach.contains(from) && measuredApart(to))

    def changes(subtable: Subtable): Boolean =
      subtable match
        case Subtable.Single(mapping)           => any(mapping.toVector)
        case Subtable.Alternate(mapping)        => any(AsciiReach.pairs(mapping))
        case Subtable.ReverseSingle(_, mapping) => any(mapping.toVector)
        case _                                  => false

  /** A rule's positions with any character before them, and with any after: a glyph swapped in context changes the pair
    * it makes with the character on either side, whose own pair shaped alone lacks the context. Rules of a single
    * position swap wherever their glyph is, so pairs show them.
    */
  private def withNeighbours(slots: Vector[Slot], reach: AsciiReach): Vector[Vector[AsciiCharSet]] =
    val sets = slots.map(reach.charsOf)
    if slots.size < 2 || sets.exists(_.isEmpty) then Vector.empty
    else Vector(AnyAscii +: sets, sets :+ AnyAscii)

  private val AnyAscii = AsciiCharSet.of((' ' to '~').mkString)

  private def tableOf(typeface: Typeface, tag: String): Option[Array[Byte]] =
    Option(typeface.getTableData(tag)).map(data =>
      try data.getBytes
      finally data.close()
    )

  private def asciiGlyphsOf(typeface: Typeface): IArray[Int] =
    IArray.unsafeFromArray(
      typeface.getUTF32Glyphs(Array.tabulate(AsciiCharSet.Span)(_ + AsciiCharSet.First)).map(_ & 0xffff)
    )

  /** Every glyph's advance in font units, unhinted, so two glyphs of one design width compare equal. */
  private def widthsOf(typeface: Typeface): IArray[Float] =
    val font = new Font(typeface, typeface.getUnitsPerEm.toFloat)
    try
      font.setSubpixel(true)
      font.setLinearMetrics(true)
      font.setHinting(FontHinting.NONE)
      IArray.unsafeFromArray(font.getWidths(Array.tabulate(typeface.getGlyphsCount)(_.toShort)))
    finally font.close()

/** The glyphs printable ASCII can be set in once substitutions have run, and the characters each can stand for: the
  * glyphs the font maps ASCII to, closed under the single, alternate and reverse single substitutions shaping applies.
  */
final private[skia] case class AsciiReach(chars: Map[Int, AsciiCharSet]):

  def glyphs: Iterable[Int] = chars.keys

  def contains(glyph: Int): Boolean = chars.contains(glyph)

  def charsOf(glyph: Int): AsciiCharSet = chars.getOrElse(glyph, AsciiCharSet.Empty)

  def charsOf(slot: Slot): AsciiCharSet =
    chars.foldLeft(AsciiCharSet.Empty) {
      case (set, (glyph, glyphChars)) =>
        if slot.accepts(glyph) then set.union(glyphChars) else set
    }

private[skia] object AsciiReach:

  def of(asciiGlyphs: IArray[Int], substitutions: Vector[Subtable]): AsciiReach =
    val mapped = asciiGlyphs.toVector.zipWithIndex.foldLeft(Map.empty[Int, AsciiCharSet]) {
      case (chars, (glyph, index)) =>
        chars.updated(glyph, chars.getOrElse(glyph, AsciiCharSet.Empty).union(AsciiCharSet.of((' ' + index).toChar)))
    }
    AsciiReach(closed(mapped, edges(substitutions)))

  /** Every glyph a substitution may set in place of another, as (from, to). */
  def edges(substitutions: Vector[Subtable]): Vector[(Int, Int)] =
    substitutions.flatMap {
      case Subtable.Single(mapping)           => mapping.toVector
      case Subtable.Alternate(mapping)        => pairs(mapping)
      case Subtable.ReverseSingle(_, mapping) => mapping.toVector
      case _                                  => Vector.empty
    }

  def pairs(mapping: Map[Int, Vector[Int]]): Vector[(Int, Int)] =
    mapping.toVector.flatMap((from, alternates) => alternates.map(from -> _))

  @annotation.tailrec
  private def closed(chars: Map[Int, AsciiCharSet], edges: Vector[(Int, Int)]): Map[Int, AsciiCharSet] =
    val grown = edges.foldLeft(chars) {
      case (reached, (from, to)) =>
        reached.get(from).fold(reached) { fromChars =>
          val before = reached.getOrElse(to, AsciiCharSet.Empty)
          val after  = before.union(fromChars)
          if after == before then reached else reached.updated(to, after)
        }
    }
    if grown == chars then chars else closed(grown, edges)
