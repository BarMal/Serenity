package com.serenity.config

import java.util.Locale

import scala.jdk.CollectionConverters.*

import com.serenity.ui.fonts.{FontLoader, LogicalFontFamilies}
import com.typesafe.config.{Config, ConfigValueFactory}

/** The prose and UI default used to be the logical `SansSerif`, and config files and sessions written then spell it
  * out; the default is now the bundled Noto Sans (#2788). Those written before the move are read with that spelling
  * moved to the new default, once: one written since keeps `SansSerif` as a choice.
  */
object BundledProseFontMigration:

  private val familyKeys = Set(
    "typography.prose.family",
    "font.text.family",
    "font_text_family",
    "typography.ui.family",
    "font.ui.family",
    "font_ui_family"
  )

  /** `config` with a prose or UI family of `SansSerif` moved to the bundled family. */
  def toBundledDefault(config: AppConfig): AppConfig =
    val fonts = config.editorConfig.fontConfig
    config.withFontConfig(
      fonts.copy(textFontFamily = moved(fonts.textFontFamily), uiFontFamily = moved(fonts.uiFontFamily))
    )

  private[config] def toBundledDefault(file: Config): Config =
    oldDefaults(file).foldLeft(file)((kept, path) =>
      kept.withValue(path, ConfigValueFactory.fromAnyRef(FontLoader.BundledProseFontFamily))
    )

  private[config] def notes(file: Config): List[String] =
    oldDefaults(file).map(path =>
      s"${path.stripPrefix("\"").stripSuffix("\"")} = SansSerif was the old default, so it now uses the bundled " +
        s"${FontLoader.BundledProseFontFamily}; set it to SansSerif again to keep the system's face."
    )

  private def moved(family: String): String =
    if isOldDefault(family) then FontLoader.BundledProseFontFamily else family

  private def isOldDefault(family: String): Boolean = family.trim.equalsIgnoreCase(LogicalFontFamilies.SansSerif)

  private def oldDefaults(file: Config): List[String] =
    for
      entry <- file.entrySet().asScala.toList
      if familyKeys.contains(entry.getKey.stripPrefix("\"").stripSuffix("\"").toLowerCase(Locale.ROOT))
      if entry.getValue.unwrapped() match
        case family: String => isOldDefault(family)
        case _              => false
    yield entry.getKey
