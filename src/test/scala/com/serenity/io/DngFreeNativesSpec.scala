package com.serenity.io

import java.nio.file.{Files, Paths}

import scala.io.Source

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Skiko natives Serenity ships are built without the Adobe DNG SDK (#2028), whose licence conflicts with the GPL,
  * so nothing about it may remain in the notices, and the runtime classpath may carry only the project's own build of
  * the natives, never JetBrains' stock jar that contains it.
  */
class DngFreeNativesSpec extends AnyFlatSpec with Matchers:

  private def runtimeModules: List[String] =
    val source = Source.fromInputStream(getClass.getResourceAsStream("/licences/runtime-modules.txt"), "UTF-8")
    try source.getLines().toList.filter(_.nonEmpty)
    finally source.close()

  /** Skiko's runtime families since 0.158.0: the core library (Skia itself), and the ganesh and platform libraries that
    * link against it (#2879).
    */
  private val runtimeFamilies = List("skiko-awt-runtime", "skiko-ganesh-awt-runtime", "skiko-platform-awt-runtime")

  "The runtime classpath" should "carry the project's own build of every Skiko runtime family" in
    runtimeFamilies.foreach { family =>
      withClue(s"$family: ")(runtimeModules.filter(_.startsWith(s"io.github.barmal:$family-")) should have size 1)
    }

  it should "not carry JetBrains' stock Skiko runtime natives, which contain the DNG SDK" in
    runtimeFamilies.foreach { family =>
      withClue(s"$family: ")(runtimeModules.filter(_.startsWith(s"org.jetbrains.skiko:$family-")) shouldBe empty)
    }

  it should "still take the Skiko API classes from Maven Central" in {
    runtimeModules should contain allOf (
      "org.jetbrains.skiko:skiko-awt",
      "org.jetbrains.skiko:skiko-ganesh-awt",
      "org.jetbrains.skiko:skiko-platform-awt"
    )
  }

  "The shipped notices" should "carry neither the Adobe DNG SDK's licence nor an entry for it or for PIEX" in {
    val notices = LicenceNotices.notices.unsafeRunSync()

    notices should not include "DNG SDK License Agreement"
    notices should not include "| Adobe DNG SDK |"
    notices should not include "| PIEX |"
    notices should not include "dng_sdk"
  }

  they should "list the project's own Skiko natives with their licence" in {
    val notices = LicenceNotices.notices.unsafeRunSync()

    runtimeFamilies.foreach { family =>
      notices should include(s"| io.github.barmal:$family-")
      notices should not include s"| org.jetbrains.skiko:$family-"
    }
  }

  "The third-party texts" should "hold no Adobe DNG SDK licence" in {
    Files.exists(Paths.get("third-party", "texts", "Adobe-DNG-SDK.txt")) shouldBe false
  }

  "The natives version the build asks for" should "be the one the Skiko workflow publishes" in {
    def valueOf(path: String, pattern: scala.util.matching.Regex): Option[String] =
      pattern.findFirstMatchIn(Files.readString(Paths.get(path))).map(_.group(1))

    val asked     = valueOf("build.sbt", """val skikoNativesVersion = "([^"]+)"""".r)
    val published = valueOf("ci/skiko/natives-version.env", """(?m)^NATIVES_VERSION=(\S+)""".r)

    asked should not be empty
    published should not be empty
    asked shouldBe published
  }
