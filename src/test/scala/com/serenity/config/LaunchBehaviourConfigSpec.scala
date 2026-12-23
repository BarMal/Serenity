package com.serenity.config

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What Serenity opens to when it starts without a file (#2422): the start page, as it always has, unless the config
  * says to open the last session.
  */
class LaunchBehaviourConfigSpec extends AnyFlatSpec with Matchers:

  private def load(text: String): ConfigLoadResult =
    val file: Path = TestTemp.file("serenity-launch", ".conf")
    try
      Files.writeString(file, text)
      ConfigManager.loadConfigResultIO(Some(file.toString)).unsafeRunSync() match
        case Right(result) => result
        case Left(error)   => fail(s"expected the load to succeed, received $error")
    finally Files.deleteIfExists(file): Unit

  "the launch behaviour" should "be the start page by default" in {
    AppConfig.default.launchBehaviour shouldBe LaunchBehaviour.StartPage
  }

  it should "read both choices from the config file" in {
    load("startup.on_launch = start-page").config.launchBehaviour shouldBe LaunchBehaviour.StartPage
    load("startup.on_launch = last-session").config.launchBehaviour shouldBe LaunchBehaviour.LastSession
  }

  it should "keep the start page and report the entry when the value is not one it knows" in {
    val result = load("startup.on_launch = sometimes")

    result.config.launchBehaviour shouldBe LaunchBehaviour.StartPage
    result.report.invalidEntries.map(_.key) should contain("startup.on_launch")
  }

  it should "be changed by its setter alone" in {
    AppConfig.default.withLaunchBehaviour(LaunchBehaviour.LastSession) shouldBe
      AppConfig.default.copy(launchBehaviour = LaunchBehaviour.LastSession)
  }
