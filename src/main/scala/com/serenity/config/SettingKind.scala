package com.serenity.config

/** What a setting's value can be, as plain data, so that whatever offers the setting can pick a control for it.
  *
  * It is set where the setting's codec is built, beside the parser it describes. Bounds and names are values rather
  * than functions on purpose: the start-up cache has little room left for more lambdas.
  */
enum SettingKind:
  case Toggle

  /** One of `values`, spelled as the config file writes them. */
  case Choice(values: List[String])

  /** Any number of `items`, in an order that matters. */
  case Several(items: List[String])

  /** A value outside the bounds is refused or pulled back to the nearest one; which of the two is the setting's own. */
  case Number(min: Option[BigDecimal] = None, max: Option[BigDecimal] = None, whole: Boolean)

  /** `#RRGGBB`, or one of `names` for a colour the theme supplies. */
  case Colour(names: List[String] = Nil)

  /** `accepts` describes the spelling when not every text will do. */
  case Text(accepts: Option[String] = None)
  case TextList

  /** A `kind` that can also be left unset, which the config file writes as `marker`. */
  case Optional(marker: String, kind: SettingKind)

  /** The kind of the value when there is one. */
  def present: SettingKind =
    this match
      case Optional(_, kind) => kind.present
      case kind              => kind

  def absentMarker: Option[String] =
    this match
      case Optional(marker, _) => Some(marker)
      case _                   => None

  /** The same kind held within bounds, for a kind that has them. */
  def within(min: Option[BigDecimal], max: Option[BigDecimal]): SettingKind =
    this match
      case number: Number => number.copy(min = min.orElse(number.min), max = max.orElse(number.max))
      case other          => other

object SettingKind:
  val Whole: SettingKind   = Number(whole = true)
  val Decimal: SettingKind = Number(whole = false)
