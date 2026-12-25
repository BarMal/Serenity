package com.serenity.app

import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.config.{AppConfig, ConfigError, ConfigLoadResult, ConfigMigrationReport, LaunchConfigRead}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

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
