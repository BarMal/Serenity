package com.serenity.config

import java.util.Locale

import scala.jdk.CollectionConverters.*

import com.typesafe.config.Config

/** The minimal layout used to run text to the window's edge, and config files and sessions written then spell the zero
  * margins out; it now keeps a margin at each side. Those written before are read with a zero margin moved to the
  * layout's own, once: one written since is a choice.
  */
object TextMarginMigration:

  private val sides    = List("editor.text_area.left", "editor.text_area.right")
  private val allSides = sides.toSet ++ Set("editor.text_area.top", "editor.text_area.bottom")

  final private case class OldDefault(path: String, name: String)

  def toLayoutMargin(config: AppConfig): AppConfig =
    if config.uiLayout != UiLayout.Minimal then config
    else
      val insets = config.surfaceConfig.textAreaInsets
      val zero   = List(insets.left, insets.right).zip(sides).collect { case (Gutter.Zero, key) => key }
      LayoutPreset.adopt(config, UiLayout.Minimal, zero.toSet)

  private[config] def withoutOldDefault(file: Config): Config =
    oldDefaults(file).foldLeft(file)((kept, found) => kept.withoutPath(found.path))

  private[config] def notes(file: Config): List[String] =
    Option(oldDefaults(file))
      .filter(_.nonEmpty)
      .map { found =>
        val names = found.map(_.name).sorted.mkString(" and ")
        s"text now keeps a margin at the window's edge; it was 0, the old default. Set $names to 0 to run it to the " +
          "edge again."
      }
      .toList

  /** The zero margins of a file the app wrote whole, which names all four sides. A file naming fewer was written by
    * hand, so a zero in it is a choice, even with no version, which reads as an old one.
    */
  private def oldDefaults(file: Config): List[OldDefault] =
    val entries = file.entrySet().asScala.toList.map(entry => (entry.getKey, unquoted(entry.getKey), entry.getValue))
    val margins = entries.flatMap {
      case (path, name, value) =>
        ConfigRegistry
          .find(name.toLowerCase(Locale.ROOT))
          .map(_.key)
          .filter(allSides.contains)
          .map((_, path, name, value))
    }
    val writtenWhole = margins.map(_._1).toSet == allSides
    if !writtenWhole || LayoutPreset.chosenBy(entries.map((_, name, value) => name -> value)) != UiLayout.Minimal then
      Nil
    else
      margins.collect {
        case (key, path, name, value) if sides.contains(key) && isZero(value.unwrapped()) => OldDefault(path, name)
      }

  private def isZero(value: Any): Boolean =
    value match
      case number: Number => number.doubleValue == 0.0
      case _              => false

  private def unquoted(path: String): String = path.stripPrefix("\"").stripSuffix("\"")
