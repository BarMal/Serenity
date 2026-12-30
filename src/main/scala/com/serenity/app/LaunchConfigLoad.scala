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
  ConfigVersion,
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
    *
    * A file in an older format is written back in the current one by `upgrade`, so later launches have nothing to say
    * about its format; this one says once where the file as it was was kept. If it cannot be written back, the session
    * still runs with it upgraded in memory and the warnings say so, as every launch did before.
    */
  def reported(
    outcome: Either[ConfigError, ConfigLoadResult],
    upgrade: ConfigLoadResult => IO[Either[ConfigError, Option[ConfigManager.Upgraded]]] =
      ConfigManager.upgradeOnDiskIO(ConfigManager.defaultConfigPath, _)
  )(using logger: Logger[IO]): IO[(ConfigLoadResult, Option[String])] =
    val path = ConfigManager.defaultConfigPath
    for
      attempt <- outcome.toOption.filter(_.report.migratedFrom.nonEmpty).traverse(upgrade)
      upgraded = attempt.flatMap(_.toOption.flatten)
      (loaded, loadNotice) = ConfigNotice.forOutcome(
        path,
        upgraded.fold(outcome)(done => outcome.map(_.copy(report = done.report)))
      )
      upgradeNotice = upgraded
        .zip(outcome.toOption)
        .flatMap((done, read) => ConfigNotice.forUpgrade(path, done.backup, read.report.migrationNotes))
      notice = Option(List(upgradeNotice, loadNotice).flatten.mkString(" ")).filter(_.nonEmpty)
      _ <- outcome.left.toOption.traverse_(error =>
        logger.error(error.cause.getOrElse(new RuntimeException(error.message)))(s"[CONFIG] ${error.message}")
      )
      _ <- upgraded.traverse_(done =>
        logger.info(
          s"[CONFIG] Upgraded $path to config version ${ConfigVersion.Current.value}; the file as it was is kept at " +
            done.backup.toString
        )
      )
      _ <- attempt.flatMap(_.left.toOption).traverse_(error => logger.warn(s"[CONFIG] ${error.message}"))
      _ <- ConfigMigrationWarning
        .message(path, loaded.report)
        .fold(IO.unit)(message => logger.warn(message))
      // The warning above already lists deprecated, unknown, removed and invalid entries.
      _ <- loaded.report.diagnostics.collect {
        case diagnostic @ (_: ConfigDiagnostic.ConflictingHotkey | _: ConfigDiagnostic.NewerFileVersion |
            _: ConfigDiagnostic.Migrated) =>
          logger.warn(s"[CONFIG] ${diagnostic.message}")
      }.sequence_
    yield (loaded, notice)
