package com.serenity.app

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import com.serenity.config.{
  AppConfig,
  ConfigError,
  ConfigLoadResult,
  ConfigManager,
  ConfigMigrationReport,
  ConfigVersion,
  LaunchConfigRead,
  MigrationNote
}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger

class LaunchConfigLoadSpec extends AnyFlatSpec with Matchers:

  private def aheadOf(content: String): LaunchConfigRead =
    val path: Path = TestTemp.file("serenity-launch-config-load", ".conf")
    Files.writeString(path, content)
    LaunchConfigRead.start(path).unsafeRunSync()

  private val readAgain: Either[ConfigError, ConfigLoadResult] =
    Right(ConfigLoadResult(AppConfig.default.withMinimumPaneWidth(77), ConfigMigrationReport.empty))

  private def load(safeMode: Boolean, configMoved: Boolean, ahead: Option[LaunchConfigRead]) =
    LaunchConfigLoad(safeMode, configMoved, ahead, IO.pure(readAgain)).unsafeRunSync()

  "A launch's config" should "come from the read made ahead of the window, not a second read" in {
    val ahead = aheadOf("editor.tab_size = 2\n")
    load(safeMode = false, configMoved = false, Some(ahead)) shouldBe ahead.loaded.unsafeRunSync()
  }

  it should "be read afresh when the launch read nothing ahead" in
    (load(safeMode = false, configMoved = false, None) shouldBe readAgain)

  it should "be read afresh when a reset moved the file the read ahead saw" in
    (load(safeMode = false, configMoved = true, Some(aheadOf("editor.tab_size = 2\n"))) shouldBe readAgain)

  it should "be safe mode's own whatever was read, since safe mode never reads the user's config" in {
    val safe = Right(ConfigLoadResult(SafeMode.config, ConfigMigrationReport.empty))
    load(safeMode = true, configMoved = false, Some(aheadOf("editor.tab_size = 2\n"))) shouldBe safe
    load(safeMode = true, configMoved = false, None) shouldBe safe
  }

  "The read ahead of the window" should "be made for a windowed launch that reads the user's config" in {
    GraphicsStartup
      .configReadAhead(GraphicsStartup.Launch(windowed = true, safeMode = false))
      .unsafeRunSync()
      .isDefined shouldBe true
  }

  it should "not be made for safe mode, which never reads the user's config" in {
    GraphicsStartup
      .configReadAhead(GraphicsStartup.Launch(windowed = true, safeMode = true))
      .unsafeRunSync() shouldBe None
  }

  it should "not be made for a terminal launch, whose log routing is not in place before the load could log" in {
    GraphicsStartup
      .configReadAhead(GraphicsStartup.Launch(windowed = false, safeMode = false))
      .unsafeRunSync() shouldBe None
  }

  final private case class Logged(level: String, message: String)

  private class RecordingLogger(ref: Ref[IO, Vector[Logged]]) extends Logger[IO]:
    private def record(level: String, message: String): IO[Unit]   = ref.update(_ :+ Logged(level, message))
    override def error(t: Throwable)(message: => String): IO[Unit] = record("error", message)
    override def warn(t: Throwable)(message: => String): IO[Unit]  = record("warn", message)
    override def info(t: Throwable)(message: => String): IO[Unit]  = record("info", message)
    override def debug(t: Throwable)(message: => String): IO[Unit] = record("debug", message)
    override def trace(t: Throwable)(message: => String): IO[Unit] = record("trace", message)
    override def error(message: => String): IO[Unit]               = record("error", message)
    override def warn(message: => String): IO[Unit]                = record("warn", message)
    override def info(message: => String): IO[Unit]                = record("info", message)
    override def debug(message: => String): IO[Unit]               = record("debug", message)
    override def trace(message: => String): IO[Unit]               = record("trace", message)

  private val migrated: ConfigLoadResult =
    ConfigLoadResult(
      AppConfig.default.withMinimumPaneWidth(77),
      ConfigMigrationReport.empty.copy(
        version = ConfigVersion(2),
        migratedFrom = Some(ConfigVersion(2)),
        migrationNotes = List(MigrationNote(ConfigVersion(2), "java2d is no longer a renderer; using auto"))
      )
    )

  /** What reporting `outcome` logs, and the config and notice it settles on, upgrading with `upgrade`. */
  private def reportedWith(
    outcome: Either[ConfigError, ConfigLoadResult],
    upgrade: ConfigLoadResult => IO[Either[ConfigError, Option[ConfigManager.Upgraded]]]
  ): (Vector[Logged], ConfigLoadResult, Option[String]) =
    (for
      logged <- Ref.of[IO, Vector[Logged]](Vector.empty)
      given Logger[IO] = RecordingLogger(logged)
      (result, notice) <- LaunchConfigLoad.reported(outcome, upgrade)
      lines            <- logged.get
    yield (lines, result, notice)).unsafeRunSync()

  "A config read in an older format" should "be upgraded on disk and say so once, at info, naming the backup" in {
    val backup = Path.of("/configs/config.conf.bak-20261228T150000000Z")
    val (logged, result, _) =
      reportedWith(
        Right(migrated),
        _ => IO.pure(Right(Some(ConfigManager.Upgraded(backup, ConfigMigrationReport.empty))))
      )
    logged.filter(_.level == "warn") shouldBe empty
    logged.filter(_.level == "info").map(_.message).filter(_.contains(backup.toString)) should have size 1
    result.config shouldBe migrated.config
  }

  it should "say on the start page what the upgrade changed, since the upgraded file no longer shows it" in {
    val backup = Path.of("/configs/config.conf.bak-20261228T150000000Z")
    val upgrade: ConfigLoadResult => IO[Either[ConfigError, Option[ConfigManager.Upgraded]]] =
      _ => IO.pure(Right(Some(ConfigManager.Upgraded(backup, ConfigMigrationReport.empty))))

    val (_, _, notice) = reportedWith(Right(migrated), upgrade)
    val quiet          = migrated.copy(report = migrated.report.copy(migrationNotes = Nil))

    notice.exists(_.contains("java2d is no longer a renderer; using auto")) shouldBe true
    notice.exists(_.contains(backup.toString)) shouldBe true
    reportedWith(Right(quiet), upgrade)._3 shouldBe None
  }

  it should "warn as before, and why the file was left, when it cannot be upgraded on disk" in {
    val refused             = ConfigError("upgrade", Path.of("/configs/config.conf"), "could not back it up first")
    val (logged, result, _) = reportedWith(Right(migrated), _ => IO.pure(Left(refused)))
    val warnings            = logged.filter(_.level == "warn").map(_.message)
    warnings.exists(_.contains("Deprecated config format detected")) shouldBe true
    warnings.exists(_.contains("config upgraded from version 2")) shouldBe true
    warnings.exists(_.contains("could not back it up first")) shouldBe true
    result.config shouldBe migrated.config
  }

  "A config read in the current format" should "not be offered for upgrade" in {
    val current = Right(ConfigLoadResult(AppConfig.default, ConfigMigrationReport.empty))
    val (logged, _, _) =
      reportedWith(current, _ => IO.raiseError(new AssertionError("a current file was offered for upgrade")))
    logged shouldBe empty
  }
