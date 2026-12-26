package com.serenity.ui.skia

import scala.util.Try

/** Reads a font's GSUB, GPOS and GDEF tables from their bytes, and says which of their lookups shaping printable ASCII
  * applies. Whatever cannot be read with certainty is a failure, so the caller can refuse the face rather than measure
  * it by a guess.
  */
private[skia] object OpenTypeLayout:

  /** The scripts HarfBuzz shapes printable ASCII under: `latn`, or for a font without it the default script, which
    * `hb_ot_layout_table_select_script` (harfbuzz `src/hb-ot-layout.cc`) finds as `DFLT` or `dflt`. Every language
    * system of each is read, since the shaper's language is the host's.
    */
  private val AsciiScripts = Set("DFLT", "dflt", "latn")

  private val MaxRecords = 0xffffL

  def read(bytes: Array[Byte], kind: LayoutKind): Either[String, LayoutTable] =
    Try(layout(new TableBytes(IArray.unsafeFromArray(bytes)), kind)).toEither.left
      .map(failure => s"$kind table unreadable: $failure")
      .flatten

  /** GDEF's glyph classes, which say which glyphs a lookup flag skips. */
  def glyphClasses(bytes: Array[Byte]): Either[String, ClassDef] =
    Try {
      val table  = new TableBytes(IArray.unsafeFromArray(bytes))
      val offset = table.u16(4)
      if table.u16(0) != 1 then Left(s"GDEF version ${table.u16(0)}")
      else if offset == 0 then Right(ClassDef.Empty)
      else ClassDef.at(table, offset).toRight("GDEF glyph classes unreadable")
    }.toEither.left.map(failure => s"GDEF unreadable: $failure").flatten

  /** The lookups shaping applies with `features` on, and every lookup those apply through their contextual rules. */
  def appliedLookups(table: LayoutTable, features: Set[String]): Either[String, Set[Int]] =
    activeLookups(table, features).flatMap(active => withNested(table, active, active))

  private def activeLookups(table: LayoutTable, features: Set[String]): Either[String, Set[Int]] =
    val listed = table.languages.flatMap(language => language.required.toVector ++ language.features)
    val chosen = table.languages
      .flatMap(language =>
        language.required.toVector ++
          language.features.filter(index => table.features.lift(index).exists(feature => features(feature.tag)))
      )
      .toSet
    val lookups = chosen.flatMap(index => table.features.lift(index).toVector.flatMap(_.lookups)) ++
      table.variations.filter(variation => chosen(variation.featureIndex)).flatMap(_.lookups)
    listed.find(_ >= table.features.size) match
      case Some(index) => Left(s"language system names feature $index of ${table.features.size}")
      case None        => withinLookups(table, lookups)

  @annotation.tailrec
  private def withNested(table: LayoutTable, found: Set[Int], frontier: Set[Int]): Either[String, Set[Int]] =
    if frontier.isEmpty then Right(found)
    else
      val next = frontier.flatMap(index => nestedOf(table.lookups(index))) -- found
      withinLookups(table, next) match
        case Left(reason) => Left(reason)
        case Right(valid) => withNested(table, found ++ valid, valid)

  private def withinLookups(table: LayoutTable, lookups: Set[Int]): Either[String, Set[Int]] =
    lookups
      .find(_ >= table.lookups.size)
      .fold(Right(lookups))(index => Left(s"lookup $index named of ${table.lookups.size}"))

  private def nestedOf(lookup: Lookup): Vector[Int] =
    lookup.subtables.flatMap {
      case Subtable.Contextual(rules) => rules.flatMap(_.nested)
      case _                          => Vector.empty
    }

  private def layout(table: TableBytes, kind: LayoutKind): Either[String, LayoutTable] =
    val major = table.u16(0)
    val minor = table.u16(2)
    if major != 1 then Left(s"$kind table version $major.$minor")
    else
      val variationsAt = if minor >= 1 then table.offset32(0, 10) else 0
      variations(table, variationsAt).map(substitutions =>
        LayoutTable(
          features(table, table.u16(6)),
          languages(table, table.u16(4)),
          substitutions,
          lookups(table, table.u16(8), kind)
        )
      )

  private def languages(table: TableBytes, at: Int): Vector[LangSys] =
    if at == 0 then Vector.empty
    else
      Vector
        .tabulate(table.u16(at))(index => (table.tag(at + 2 + 6 * index), at + table.u16(at + 6 + 6 * index)))
        .collect { case (tag, script) if AsciiScripts(tag) => script }
        .flatMap { script =>
          val others = Vector.tabulate(table.u16(script + 2))(index => table.u16(script + 8 + 6 * index))
          (table.u16(script) +: others).filter(_ != 0).map(offset => langSys(table, script + offset))
        }

  private def langSys(table: TableBytes, at: Int): LangSys =
    val required = table.u16(at + 2)
    LangSys(Option.when(required != 0xffff)(required), table.u16s(at + 6, table.u16(at + 4)))

  private def features(table: TableBytes, at: Int): Vector[Feature] =
    if at == 0 then Vector.empty
    else
      Vector.tabulate(table.u16(at)) { index =>
        val record = at + 2 + 6 * index
        Feature(table.tag(record), featureLookups(table, at + table.u16(record + 4)))
      }

  private def featureLookups(table: TableBytes, feature: Int): Vector[Int] =
    table.u16s(feature + 4, table.u16(feature + 2))

  /** Every feature a variable font substitutes under some axis values, whatever values the face is set at. */
  private def variations(table: TableBytes, at: Int): Either[String, Vector[FeatureSubstitution]] =
    if at == 0 then Right(Vector.empty)
    else
      val count = table.u32(at + 4)
      if table.u16(at) != 1 || count > MaxRecords then Left(s"feature variations version ${table.u16(at)}, $count")
      else
        Right(
          Vector
            .tabulate(count.toInt) { index =>
              val substitutions = table.offset32(at, at + 8 + 8 * index + 4)
              Vector.tabulate(table.u16(substitutions + 4)) { record =>
                val recordAt = substitutions + 6 + 6 * record
                FeatureSubstitution(
                  table.u16(recordAt),
                  featureLookups(table, table.offset32(substitutions, recordAt + 2))
                )
              }
            }
            .flatten
        )

  private def lookups(table: TableBytes, at: Int, kind: LayoutKind): Vector[Lookup] =
    if at == 0 then Vector.empty
    else table.u16s(at + 2, table.u16(at)).map(offset => OpenTypeLookups.lookup(table, at + offset, kind))
