package com.serenity.ui.skia

import com.serenity.ui.skia.FontFamilyRecord.Offered

/** What is known of each family the font manager lists, by the name it lists it under: how the app offers it, or `None`
  * where it does not.
  */
final case class FontFamilyRecord(families: Map[String, Option[Offered]]):

  /** The record of exactly `names`, asking `classify` only about those this one lacks. */
  def updated(names: List[String])(classify: String => Option[Offered]): FontFamilyRecord =
    FontFamilyRecord(names.distinct.map(name => name -> families.getOrElse(name, classify(name))).toMap)

  /** Two listed names can lead to one face, so a family is offered once. */
  def offered: List[Offered] =
    families.values.flatten.toList
      .filterNot(_.name.isBlank)
      .sortBy(_.name)
      .distinctBy(_.name.toLowerCase)

object FontFamilyRecord:

  /** `name` is the one the family's face reports, which a listed name may only be an alias of. */
  final case class Offered(name: String, fixedPitch: Boolean)

  val empty: FontFamilyRecord = FontFamilyRecord(Map.empty)
