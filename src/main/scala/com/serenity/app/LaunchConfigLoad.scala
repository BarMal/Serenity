package com.serenity.app

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.config.{
  ConfigDiagnostic,
  ConfigError,
  ConfigLoadResult,
  ConfigManager,
  ConfigMigrationReport,
  ConfigMigrationWarning,
  ConfigNotice,
  LaunchConfigRead
}
import org.typelevel.log4cats.Logger

/** The config a launch runs with. */
object LaunchConfigLoad:

  /** Safe mode never reads the user's config, so a file it cannot parse is not even set aside. Otherwise the read made
    * ahead of the window is used, unless a reset has since moved the file it read; a launch without one reads afresh.
    */
  def apply(
    safeMode: Boolean,
    configMoved: Boolean,
    ahead: Option[LaunchConfigRead],
    readAgain: IO[Either[ConfigError, ConfigLoadResult]] = ConfigManager.loadConfigResultIO()
  ): IO[Either[ConfigError, ConfigLoadResult]] =
    if safeMode then IO.pure(Right(ConfigLoadResult(SafeMode.config, ConfigMigrationReport.empty)))
    else ahead.filterNot(_ => configMoved).fold(readAgain)(_.loaded)

  /** The config to run with and the notice the start page shows for it, with what went wrong logged.
    *
    * Only a file that cannot be parsed at all means defaults for the session. It is left exactly as it is, and saving
    * is refused while it stays that way. Anything less costs only the settings that were invalid, and the start page
    * names them: the log is invisible in TUI mode, where stderr goes to nowhere.
    */
  def reported(outcome: Either[ConfigError, ConfigLoadResult])(using
    logger: Logger[IO]
  ): IO[(ConfigLoadResult, Option[String])] =
    val (loaded, notice) = ConfigNotice.forOutcome(ConfigManager.defaultConfigPath, outcome)
    for
      _ <- outcome.left.toOption.traverse_(error =>
        logger.error(error.cause.getOrElse(new RuntimeException(error.message)))(s"[CONFIG] ${error.message}")
      )
      _ <- ConfigMigrationWarning
        .message(ConfigManager.defaultConfigPath, loaded.report)
        .fold(IO.unit)(message => logger.warn(message))
      // The warning above already lists deprecated, unknown, removed and invalid entries.
      _ <- loaded.report.diagnostics.collect {
        case diagnostic @ (_: ConfigDiagnostic.ConflictingHotkey | _: ConfigDiagnostic.NewerFileVersion |
            _: ConfigDiagnostic.Migrated) =>
          logger.warn(s"[CONFIG] ${diagnostic.message}")
      }.sequence_
    yield (loaded, notice)
