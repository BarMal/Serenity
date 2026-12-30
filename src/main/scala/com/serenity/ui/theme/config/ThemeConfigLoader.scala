package com.serenity.ui.theme.config

import java.nio.file.{Files, Path, Paths}
import java.util.zip.ZipFile

import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

import cats.effect.IO
import pureconfig.*
import pureconfig.error.ConfigReaderFailures

object ThemeConfigLoader:

  /** Fallback returned by `listBundledThemes` when the bundled `themes/` resource directory can't be read as a
    * filesystem path (e.g. running from a packaged JAR). Derived from `DefaultThemes.allInternal` so it can never name
    * a theme that isn't actually registered internally -- it previously hardcoded `List("dark", "light")`, names that
    * no longer match any internal theme key (issue #1429).
    */
  def bundledThemesFallback: List[String] =
    com.serenity.ui.theme.DefaultThemes.allInternal.keys.toList.sorted

  /** The themes in `folder` of what the application was loaded from: its jar when packaged, a folder of classes when
    * not.
    */
  private[config] def themeNamesIn(application: Path, folder: String): List[String] =
    val files =
      if Files.isDirectory(application) then entriesOf(application.resolve(folder)).map(_.getFileName.toString)
      else jarEntriesUnder(application, s"$folder/")
    files.filter(_.endsWith(".conf")).map(_.stripSuffix(".conf")).sorted

  private def jarEntriesUnder(jar: Path, prefix: String): List[String] =
    Using.resource(new ZipFile(jar.toFile))(
      _.stream().iterator().asScala.map(_.getName).filter(_.startsWith(prefix)).map(_.stripPrefix(prefix)).toList
    )

  private def entriesOf(folder: Path): List[Path] =
    Using.resource(Files.list(folder))(_.iterator().asScala.toList)

class ThemeConfigLoader:

  /** Load theme configuration from a file path */
  def loadThemeFromFile(path: Path): IO[ThemeConfig] =
    for
      exists <- IO.blocking(Files.exists(path))
      _      <- IO.unlessA(exists)(IO.raiseError(new RuntimeException(s"Theme file not found: $path")))
      config <- loadThemeConfig(
        ConfigSource.file(path),
        failures => s"Failed to load theme config: ${failures.prettyPrint()}"
      )
    yield config

  /** Load theme configuration from classpath resource */
  def loadThemeFromResource(resourcePath: String): IO[ThemeConfig] =
    loadThemeConfig(
      ConfigSource.resources(resourcePath),
      failures => s"Failed to load theme config from resource: ${failures.prettyPrint()}"
    )

  /** Load theme configuration from string (useful for testing) */
  def loadThemeFromString(configString: String): IO[ThemeConfig] =
    loadThemeConfig(
      ConfigSource.string(configString),
      failures => s"Failed to parse theme config: ${failures.prettyPrint()}"
    )

  /** List available theme files in a directory */
  def listAvailableThemes(themesDir: Path): IO[List[Path]] =
    IO.blocking {
      if !Files.exists(themesDir) || !Files.isDirectory(themesDir) then List.empty
      else
        ThemeConfigLoader
          .entriesOf(themesDir)
          .filter(path => path.toString.endsWith(".conf") || path.toString.endsWith(".hocon"))
          .sorted
    }

  /** Get default themes directory in resources */
  def getDefaultThemesResourcePath: String = "themes"

  /** Get user themes directory */
  def getUserThemesDirectory: Path =
    val homeDir = System.getProperty("user.home")
    Paths.get(homeDir, ".serenity", "themes")

  /** Ensure user themes directory exists */
  def ensureUserThemesDirectory: IO[Path] =
    IO.blocking {
      val userThemesDir = getUserThemesDirectory
      if !Files.exists(userThemesDir) then Files.createDirectories(userThemesDir): Unit
      userThemesDir
    }

  /** List bundled theme files from resources */
  def listBundledThemes: IO[List[String]] =
    IO.blocking {
      try
        val application = Paths.get(getClass.getProtectionDomain.getCodeSource.getLocation.toURI)
        ThemeConfigLoader.themeNamesIn(application, getDefaultThemesResourcePath)
      catch case NonFatal(_) => ThemeConfigLoader.bundledThemesFallback
    }

  private def loadThemeConfig(
    configSource: ConfigSource,
    errorMessage: ConfigReaderFailures => String
  ): IO[ThemeConfig] =
    IO.blocking(configSource.at("theme").load[ThemeConfig]).flatMap {
      case Right(config)  => IO.pure(config)
      case Left(failures) => IO.raiseError(new RuntimeException(errorMessage(failures)))
    }
