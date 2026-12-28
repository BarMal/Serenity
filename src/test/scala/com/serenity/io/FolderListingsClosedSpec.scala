package com.serenity.io

import java.nio.file.{Files, Path, Paths}

import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.app.MachineKey
import com.serenity.ui.benchmark.MachineState
import com.serenity.ui.theme.config.ThemeConfigLoader
import org.scalatest.Assertion
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A listing left open keeps its folder open until the process ends, as nothing closes it when it is collected. The
  * suite held thousands of them on the bundled themes, one or more for every state manager made.
  */
class FolderListingsClosedSpec extends AnyFlatSpec with Matchers with Eventually:

  private val ownHandles = Paths.get("/proc/self/fd")

  implicit override val patienceConfig: PatienceConfig = PatienceConfig(timeout = 20.seconds, interval = 50.millis)

  private def handlesOn(folder: Path): Int =
    val real = folder.toRealPath()
    Using
      .resource(Files.list(ownHandles))(_.iterator().asScala.toList)
      .count(handle => Try(Files.readSymbolicLink(handle)).toOption.contains(real))

  /** Other suites list the same folders at the same time, and close them. */
  private def leavesNoneOpen(folder: Path)(list: => Any): Assertion =
    assume(Files.isDirectory(ownHandles) && Files.isDirectory(folder))
    (1 to 3).foreach(_ => list)
    eventually(handlesOn(folder) shouldBe 0)

  private val loader = new ThemeConfigLoader

  "Listing the user's themes" should "close the folder" in
    TestTemp.within("theme-listing") { folder =>
      val _ = Files.writeString(folder.resolve("mine.conf"), "")
      leavesNoneOpen(folder) {
        loader.listAvailableThemes(folder).unsafeRunSync().map(_.getFileName.toString) shouldBe List("mine.conf")
      }
    }

  "Listing the bundled themes" should "close the folder" in {
    val bundled = Paths.get(getClass.getClassLoader.getResource(loader.getDefaultThemesResourcePath).toURI)
    leavesNoneOpen(bundled)(loader.listBundledThemes.unsafeRunSync() should not be empty)
  }

  "Reading the power supplies" should "close their folder" in
    leavesNoneOpen(Paths.get("/sys/class/power_supply")) {
      (MachineKey.current(None), MachineState.current)
    }
