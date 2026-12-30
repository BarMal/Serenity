package com.serenity.ui.layout

/** How the outline, and anything listing headings the way it does, shows a heading's depth (#3225): two cells further
  * in for each level it sits below the shallowest heading of its document. A symbol with no level is not indented.
  */
object OutlineIndent:

  def shallowestLevel(symbols: Iterable[Symbol]): Int = symbols.flatMap(_.level).minOption.getOrElse(1)

  def indented(symbol: Symbol, shallowest: Int): String =
    ("  " * symbol.level.fold(0)(level => (level - shallowest).max(0))) + symbol.name
