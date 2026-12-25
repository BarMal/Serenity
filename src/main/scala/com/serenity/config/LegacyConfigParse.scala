package com.serenity.config

import scala.jdk.CollectionConverters.*

import com.typesafe.config.{Config, ConfigException, ConfigFactory}

/** Reads a file in the flat `key = value` format the app writes, or `None` for a file in any other format.
  *
  * Each line is a setting of its own: a value the config library cannot parse is kept as its raw text rather than
  * failing the file, and a key is one name however many dots it holds. That used to mean one parse of the library per
  * line, 200 for the file the app writes and most of a launch's config read (#2422). The file is now parsed once, and
  * that one parse is used only where it gives exactly what the line-by-line reading gives; anywhere they could differ,
  * it declines and the file is read line by line as before.
  */
private[config] object LegacyConfigParse:

  def apply(content: String): Option[Config] =
    LegacyConfigLines.entries(content).map(entries => onePass(entries).getOrElse(lineByLine(entries)))

  /** The whole file in one parse, or `None` where that could differ from [[lineByLine]]: a substitution, which line by
    * line resolves against only the lines it names; a key written twice, whose objects one parse would merge where line
    * by line keeps the last; a line the library rejects, which line by line keeps as raw text; and a value that runs
    * into the next line or defines a key of its own, which line by line never lets it.
    */
  private[config] def onePass(entries: List[LegacyConfigLines.Entry]): Option[Config] =
    val keys  = entries.map(_.key)
    val plain = !entries.exists(_.value.contains("${")) && keys.distinct.size == keys.size
    Option
      .when(plain)(entries.map(entry => s"${quoted(entry.key)} = ${entry.value}").mkString("\n"))
      .flatMap(text =>
        try Some(ConfigFactory.parseString(text))
        catch case _: ConfigException => None
      )
      .filter(_.root.keySet.asScala.toSet == keys.toSet)
      .map(parsed =>
        ConfigFactory.parseMap(
          entries
            .map(entry => quoted(entry.key))
            .filter(parsed.hasPath)
            .map(key => key -> parsed.getValue(key).unwrapped())
            .toMap
            .asJava
        )
      )

  /** Each line parsed on its own, a substitution resolved against the lines it names. */
  private[config] def lineByLine(entries: List[LegacyConfigLines.Entry]): Config =
    val byKey = entries.map(entry => entry.key -> entry).toMap

    def referencedKeys(keys: Set[String]): Set[String] =
      val expanded = keys ++ keys.flatMap(key => byKey.get(key).toSet.flatMap(entry => substitutionKeys(entry.value)))
      if expanded == keys then keys else referencedKeys(expanded)

    val references = referencedKeys(entries.flatMap(entry => substitutionKeys(entry.value)).toSet)
    val resolutionScope = references
      .flatMap(byKey.get)
      .foldLeft(ConfigFactory.empty())((scope, entry) => lookupEntry(entry).withFallback(scope))
      .resolve()

    val resolvedEntries = entries.flatMap { entry =>
      val quotedKey = quoted(entry.key)
      try
        val resolved = ConfigFactory
          .parseString(s"$quotedKey = ${entry.value}")
          .withFallback(resolutionScope)
          .resolve()
        Option.when(resolved.hasPath(quotedKey))(quotedKey -> resolved.getValue(quotedKey).unwrapped())
      catch case _: ConfigException.Parse => Some(quotedKey -> entry.value)
    }

    ConfigFactory.parseMap(resolvedEntries.toMap.asJava)

  private def quoted(key: String): String = s""""$key""""

  private val substitutionPattern = """\$\{\??([^}]+)\}""".r

  private def substitutionKeys(value: String): Set[String] =
    substitutionPattern.findAllMatchIn(value).map(_.group(1)).toSet

  private def lookupEntry(entry: LegacyConfigLines.Entry): Config =
    try ConfigFactory.parseString(s"${entry.key} = ${entry.value}")
    catch
      case _: ConfigException.Parse =>
        ConfigFactory.parseMap(Map(entry.key -> entry.value).asJava)
