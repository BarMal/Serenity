package com.serenity.config

import java.nio.file.{Path, Paths}

/** Where the config file lives. Kept apart from [[ConfigManager]] so that naming the file starts nothing: the manager's
  * initialisation starts logging and builds the settings registry, which a launch reading ahead wants off its main
  * path.
  */
object ConfigLocation:
  val default: Path = Paths.get(System.getProperty("user.home"), ".serenity", "config.conf")
