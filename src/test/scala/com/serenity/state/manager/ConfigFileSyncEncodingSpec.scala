package com.serenity.state.manager

import java.nio.file.Path
import java.util.concurrent.atomic.AtomicInteger

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.config.{AppConfig, ConfigError, ConfigManager}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The config file's text is rendered when a write needs comparing, not when the state manager is made: rendering every
  * setting cost a normal launch 80-110 ms before its first frame (#2422).
  */
class ConfigFileSyncEncodingSpec extends AnyFlatSpec with Matchers:

  final private class Counting:
    val renders = new AtomicInteger(0)
    val saves   = new AtomicInteger(0)
    val encode: AppConfig => String = config =>
      renders.incrementAndGet(); ConfigManager.configToString(config)
    val save: (AppConfig, Path) => IO[Either[ConfigError, Unit]] = (_, _) => IO { saves.incrementAndGet(); Right(()) }

  private def syncWith(counting: Counting, starting: Option[AppConfig]): ConfigFileSync =
    ConfigFileSync.unsafe(
      TestTemp.file("serenity-config-encoding", ".conf"),
      starting,
      counting.save,
      observe = _ => IO.none,
      encode = counting.encode
    )

  private val changed = AppConfig.default.withAutoSaveDelayMillis(AppConfig.default.autoSaveConfig.delayMillis + 500)

  "A config file sync made with the config the file holds" should "render nothing until a write needs comparing" in {
    val counting = Counting()
    syncWith(counting, Some(AppConfig.default))
    counting.renders.get shouldBe 0
  }

  it should "still skip writing that same config" in {
    val counting = Counting()
    val sync     = syncWith(counting, Some(AppConfig.default))

    sync.writeIfChanged(AppConfig.default).unsafeRunSync() shouldBe Right(())

    counting.saves.get shouldBe 0
  }

  it should "still write a config that differs from it" in {
    val counting = Counting()
    val sync     = syncWith(counting, Some(AppConfig.default))

    sync.writeIfChanged(changed).unsafeRunSync() shouldBe Right(())

    counting.saves.get shouldBe 1
  }

  it should "render the config on disk once, however many writes compare against it" in {
    val counting = Counting()
    val sync     = syncWith(counting, Some(AppConfig.default))

    (1 to 3).foreach(_ => sync.writeIfChanged(AppConfig.default).unsafeRunSync())

    counting.renders.get shouldBe 1 + 3
    counting.saves.get shouldBe 0
  }
