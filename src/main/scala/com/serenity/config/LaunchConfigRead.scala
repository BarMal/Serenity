package com.serenity.config

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.util.control.NonFatal

import cats.effect.IO
import com.typesafe.config.Config

/** A launch's one read of the config file: the render settings the toolkit is chosen by, and the full load, both from a
  * single parse.
  *
  * The first parse in a process is the config library's cold start, 60-75 ms of a launch with a config file, and the
  * peek and the load used to parse the file once each (#2422). The full load starts the moment this is made and runs
  * beside the window's set-up rather than after it.
  */
final class LaunchConfigRead private (
    path: Path,
    parsed: IO[Option[Config]],
    val loaded: IO[Either[ConfigError, ConfigLoadResult]]
):

  /** What [[RenderBackendPeek.read]] gives the same file: its defaults for a file that is missing or cannot be read. It
    * logs nothing, so it can run ahead of log routing.
    *
    * A file in the flat format the app writes is scanned rather than waited for: the parse is the config library's cold
    * start, and the toolkit cannot be chosen until this answers. Anything the scan leaves goes to the parse.
    */
  def renderSettings: IO[RenderStartupSettings] =
    scanned.flatMap(_.fold(fromParse)(IO.pure))

  private def scanned: IO[Option[RenderStartupSettings]] =
    IO.blocking(Option.when(Files.exists(path))(Files.readString(path, StandardCharsets.UTF_8)))
      .map(_.flatMap(RenderBackendPeek.scan))
      .recover { case NonFatal(_) => None }

  private def fromParse: IO[RenderStartupSettings] =
    parsed
      .map(_.fold(RenderBackendPeek.Defaults)(RenderBackendPeek.settingsFrom))
      .recover { case NonFatal(_) => RenderBackendPeek.Defaults }

object LaunchConfigRead:

  // A lambda rather than the method itself, which would initialise ConfigManager here rather than on the parse's thread.
  def start(path: Path): IO[LaunchConfigRead] = start(path, file => ConfigManager.parseHoconFile(file))

  private[config] def start(path: Path, parse: Path => Config): IO[LaunchConfigRead] =
    for
      parsed <- IO.blocking(Option.when(Files.exists(path))(parse(path))).memoize
      loaded <- loadFrom(path, parsed).memoize
      // Never joined: whoever asks for the load later gets this run's result, finished or not.
      _ <- loaded.start
    yield LaunchConfigRead(path, parsed, loaded)

  /** [[ConfigManager.loadConfigResultIO]] over a parse already made: defaults for no file, and a `Left` for a file that
    * cannot be parsed or loaded.
    */
  private def loadFrom(path: Path, parsed: IO[Option[Config]]): IO[Either[ConfigError, ConfigLoadResult]] =
    parsed
      .flatMap {
        case None      => IO.pure(ConfigLoadResult(AppConfig.default, ConfigMigrationReport.empty))
        case Some(raw) => IO.blocking(ConfigManager.parseConfigResult(raw, ConfigMigrations.installed))
      }
      .map(Right(_))
      .recover {
        case error: Exception =>
          Left(ConfigError("load", path, s"Failed to load configuration: ${error.getMessage}", Some(error)))
      }
