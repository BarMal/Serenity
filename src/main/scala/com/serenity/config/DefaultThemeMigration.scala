package com.serenity.config

import scala.jdk.CollectionConverters.*

import com.serenity.ui.theme.DefaultThemeName
import com.typesafe.config.{Config, ConfigValueFactory}

/** The default theme moved from Dark to Harbour, and the theme for the operating system's dark mode with it. The app
  * wrote the old one into every whole config file, so a file from before is read as naming the new one -- unless it
  * follows the system, where the theme it names is one the user has been seeing.
  */
private[config] object DefaultThemeMigration:

  def toCurrentDefault(file: Config): Config =
    if follows(file) then file
    else
      entries(file)
        .collect { case (path, "theme.dark", DefaultThemeName.Previous) => path }
        .foldLeft(file)((kept, path) => kept.withValue(path, ConfigValueFactory.fromAnyRef(DefaultThemeName.Current)))

  private def follows(file: Config): Boolean =
    entries(file).exists((_, name, value) => name == "theme.follow_system" && value == "true")

  private def entries(file: Config): List[(String, String, String)] =
    file.entrySet().asScala.toList.map { entry =>
      (entry.getKey, entry.getKey.stripPrefix("\"").stripSuffix("\""), entry.getValue.unwrapped().toString)
    }
