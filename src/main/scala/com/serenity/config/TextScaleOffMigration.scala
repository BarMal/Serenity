package com.serenity.config

import java.util.Locale

import scala.jdk.CollectionConverters.*

import com.typesafe.config.{Config, ConfigValueFactory}

/** Version 4 files could set the text scale `off`. Once the screen's scale was applied only by the renderer (#2965),
  * `off` drew exactly as `auto` does, so it is no longer a choice of its own (#2389): it becomes `auto`.
  */
private[config] object TextScaleOffMigration:

  private val modeSpellings = Set("typography.scale.mode", "font.scale.mode", "font_scale_mode")

  private val retiredValues = Set("off", "none", "disabled")

  final private case class Retired(path: String, name: String, value: String)

  def toAuto(config: Config): Config =
    retired(config).foldLeft(config)((kept, found) => kept.withValue(found.path, ConfigValueFactory.fromAnyRef("auto")))

  def notes(config: Config): List[String] =
    retired(config).map(found =>
      s"${found.name} = ${found.value} now draws as automatic text does, so it is no longer a choice; using auto."
    )

  private def retired(config: Config): List[Retired] =
    for
      entry <- config.entrySet().asScala.toList
      name = entry.getKey.stripPrefix("\"").stripSuffix("\"")
      if modeSpellings.contains(name.toLowerCase(Locale.ROOT))
      value = entry.getValue.unwrapped().toString.trim
      if retiredValues.contains(value.toLowerCase(Locale.ROOT))
    yield Retired(entry.getKey, name, value)
