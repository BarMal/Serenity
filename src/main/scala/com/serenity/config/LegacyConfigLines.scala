package com.serenity.config

/** The flat `key = value` format the app writes: which files are in it, and their entries in file order.
  *
  * The config parser and the render keys scan both decide with this, so the scan never reads a file the parser would
  * hand to the config library's own parser instead.
  */
private[config] object LegacyConfigLines:

  final case class Entry(key: String, value: String)

  /** Every non-blank line that is not a `#` comment, as an entry; `None` when any such line is not `key = value` with a
    * plain dotted key, or when there are none.
    */
  def entries(content: String): Option[List[Entry]] =
    val lines = content.linesIterator
      .map(_.trim)
      .filter(line => line.nonEmpty && !line.startsWith("#"))
      .map { line =>
        line.split("=", 2).toList match
          case key :: value :: Nil if key.trim.matches("[A-Za-z0-9_.]+") => Some(Entry(key.trim, value.trim))
          case _                                                         => None
      }
      .toList
    Option.when(lines.nonEmpty && lines.forall(_.isDefined))(lines.flatten)
