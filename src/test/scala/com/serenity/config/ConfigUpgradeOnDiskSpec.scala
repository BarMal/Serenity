package com.serenity.config

import java.nio.file.{Files, Path}
import java.time.Instant

import scala.jdk.CollectionConverters.*

import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A config file in an older format is upgraded on disk the first time it is read, so the launches after it read it as
  * written and say nothing; the file as the user left it is kept beside it.
  */
class ConfigUpgradeOnDiskSpec extends AnyFlatSpec with Matchers:

  private val now = Instant.parse("2026-12-28T15:00:00Z")

  private val olderFile = "# my settings\nconfig.version = 2\nui.render.backend = java2d\neditor.tab_size = 3\n"

  private def written(text: String): Path =
    val directory = TestTemp.directory("serenity-config-upgrade")
    val file      = directory.resolve("config.conf")
    Files.writeString(file, text)
    file

  private def loaded(file: Path): ConfigLoadResult = ConfigManager.parseConfigResult(file, ConfigMigrations.installed)

  private def siblings(file: Path): List[Path] =
    Files.list(file.getParent).iterator.asScala.filterNot(_ == file).toList

  "A file in an older format" should "be rewritten in the current one, its old bytes kept in a backup beside it" in {
    val file     = written(olderFile)
    val original = Files.readAllBytes(file)
    val before   = loaded(file)
    before.report.migratedFrom shouldBe defined

    val upgraded = ConfigManager.upgradeOnDisk(file, before, now, ConfigMigrations.installed)

    val backup = upgraded.toOption.flatten.map(_.backup)
    backup shouldBe defined
    backup.map(_.getParent) shouldBe Some(file.getParent)
    backup.map(Files.readAllBytes(_).toSeq) shouldBe Some(original.toSeq)
    siblings(file) shouldBe backup.toList
  }

  it should "then read as written, with the same settings and nothing to report about its format" in {
    val file   = written(olderFile)
    val before = loaded(file)
    val upgraded =
      ConfigManager.upgradeOnDisk(file, before, now, ConfigMigrations.installed).toOption.flatten
    val after = loaded(file)
    after.config shouldBe before.config
    after.report.migratedFrom shouldBe None
    after.report.migrationNotes shouldBe empty
    ConfigMigrationWarning.message(file, after.report) shouldBe None
    upgraded.map(_.report) shouldBe Some(after.report)
  }

  "A file in the current format" should "be left exactly as it is, with no backup" in {
    val file     = written(s"config.version = ${ConfigVersion.Current.value}\neditor.tab_size = 3\n")
    val original = Files.readAllBytes(file)
    ConfigManager.upgradeOnDisk(file, loaded(file), now, ConfigMigrations.installed) shouldBe Right(None)
    Files.readAllBytes(file).toSeq shouldBe original.toSeq
    siblings(file) shouldBe empty
  }

  "A file from a newer version" should "be left exactly as it is, with no backup" in {
    val file     = written(s"config.version = ${ConfigVersion.Current.value + 1}\neditor.tab_size = 3\n")
    val original = Files.readAllBytes(file)
    ConfigManager.upgradeOnDisk(file, loaded(file), now, ConfigMigrations.installed) shouldBe Right(None)
    Files.readAllBytes(file).toSeq shouldBe original.toSeq
    siblings(file) shouldBe empty
  }

  "A file whose backup cannot be made" should "be left exactly as it is, and say why" in {
    val file     = written(olderFile)
    val original = Files.readAllBytes(file)
    val before   = loaded(file)
    // ConfigBackup never replaces an earlier backup, so one already at this instant's name stops the copy.
    ConfigManager.backUpConfig(file, now) shouldBe defined
    val upgraded = ConfigManager.upgradeOnDisk(file, before, now, ConfigMigrations.installed)
    upgraded.isLeft shouldBe true
    Files.readAllBytes(file).toSeq shouldBe original.toSeq
  }
