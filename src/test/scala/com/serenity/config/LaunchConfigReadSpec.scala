package com.serenity.config

import java.nio.file.{Files, Path}
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.DurationInt

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.TestTemp
import com.typesafe.config.{Config, ConfigFactory}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LaunchConfigReadSpec extends AnyFlatSpec with Matchers:

  private def file(content: String): Path =
    val path = TestTemp.file("serenity-launch-config", ".conf")
    Files.writeString(path, content)
    path

  private def missing: Path =
    val path = TestTemp.file("serenity-launch-config-missing", ".conf")
    Files.delete(path)
    path

  private def both(read: LaunchConfigRead): (RenderStartupSettings, Either[ConfigError, ConfigLoadResult]) =
    (read.renderSettings, read.loaded).tupled.unsafeRunSync()

  private def countingParse(count: AtomicInteger): Path => Config =
    path =>
      count.incrementAndGet()
      ConfigManager.parseHoconFile(path)

  "A launch's config read" should "parse the file once for the render settings and the full load together" in {
    val parses = AtomicInteger(0)
    val read   = LaunchConfigRead.start(file("ui.render.backend = skia\neditor.tab_size = 2\n"), countingParse(parses))
    both(read.unsafeRunSync())
    parses.get shouldBe 1
  }

  it should "parse it once however many times either is asked for" in {
    val parses = AtomicInteger(0)
    val read   = LaunchConfigRead.start(file("editor.tab_size = 2\n"), countingParse(parses)).unsafeRunSync()
    (read.renderSettings >> read.loaded >> read.renderSettings >> read.loaded).unsafeRunSync()
    parses.get shouldBe 1
  }

  it should "start the full load without being asked for it" in {
    val parses = AtomicInteger(0)
    LaunchConfigRead.start(file("editor.tab_size = 2\n"), countingParse(parses)).unsafeRunSync()
    (IO.sleep(10.millis) >> IO(parses.get)).iterateUntil(_ == 1).timeout(10.seconds).unsafeRunSync() shouldBe 1
  }

  it should "give the render settings the peek reads from the same file" in
    List(
      "ui.render.backend = skia\nui.render.wayland = xwayland\nui.render.skia_vsync = true\n",
      "ui.render.backend = java2d\n",
      "ui.render.backend = vulkan\n",
      "ui.render.backend = {{{"
    ).foreach { content =>
      val path = file(content)
      withClue(content)(
        LaunchConfigRead.start(path).flatMap(_.renderSettings).unsafeRunSync() shouldBe
          RenderBackendPeek.read(path).unsafeRunSync()
      )
    }

  it should "give the full load the config loader gives the same file" in {
    val path = file("editor.tab_size = 2\nui.render.backend = skia\nhotkey.save = [\"ctrl+shift+f12\"]\n")
    LaunchConfigRead.start(path).flatMap(_.loaded).unsafeRunSync() shouldBe
      ConfigManager.loadConfigResultIO(Some(path.toString)).unsafeRunSync()
  }

  it should "give defaults for both when there is no file" in {
    val (settings, loaded) = both(LaunchConfigRead.start(missing).unsafeRunSync())
    settings shouldBe RenderBackendPeek.Defaults
    loaded shouldBe Right(ConfigLoadResult(AppConfig.default, ConfigMigrationReport.empty))
  }

  it should "give the peek's defaults and the loader's error for a file that cannot be parsed" in {
    val path               = file("{ this is not a config\n")
    val (settings, loaded) = both(LaunchConfigRead.start(path).unsafeRunSync())
    settings shouldBe RenderBackendPeek.Defaults
    val expected = ConfigManager.loadConfigResultIO(Some(path.toString)).unsafeRunSync()
    loaded.left.map(error => (error.operation, error.path, error.message)) shouldBe
      expected.left.map(error => (error.operation, error.path, error.message))
    loaded.isLeft shouldBe true
  }

  it should "give the render settings of a flat file without waiting for the parse" in {
    val parseHeld = CountDownLatch(1)
    val heldParse: Path => Config = _ =>
      parseHeld.await()
      ConfigFactory.empty()
    val read = LaunchConfigRead.start(file("ui.render.backend = skia\n"), heldParse).unsafeRunSync()
    try read.renderSettings.timeout(10.seconds).unsafeRunSync().backend shouldBe RenderBackendSetting.Skia
    finally parseHeld.countDown()
  }

  "The config file a launch reads ahead" should "be the one the config manager reads and writes" in
    (ConfigLocation.default shouldBe ConfigManager.defaultConfigPath)
