package com.serenity.config

/** The shape a list row is painted in, once `ui.list_rows` is resolved against the density. */
enum ListRowShape:
  case TwoLine, OneLine

object ListRowShape:

  def forSetting(rows: ListRows, density: InterfaceDensity): ListRowShape =
    rows match
      case ListRows.TwoLine => TwoLine
      case ListRows.OneLine => OneLine
      case ListRows.Auto    => if density == InterfaceDensity.Compact then OneLine else TwoLine
