package com.serenity.testkit

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `sbt test` leaves out every test tagged [[HeapMeasurementTest]], so such a test runs only if the
  * `heapMeasurementTest` command in build.sbt names its suite; a suite it names with nothing tagged would run nothing
  * there.
  */
final class HeapMeasurementSuitesSpec extends AnyFlatSpec with Matchers:

  private val TestSources = Paths.get("src", "test", "scala")
  private val PackageLine = raw"(?m)^package\s+([\w.]+)".r
  private val SuiteClass  = raw"(?m)^(?:final\s+)?class\s+(\w+)".r
  private val Tagged      = raw"taggedAs\s*\(?\s*HeapMeasurementTest".r

  private def suiteName(path: Path, source: String): Option[String] =
    for
      pkg   <- PackageLine.findFirstMatchIn(source).map(_.group(1))
      suite <- SuiteClass.findFirstMatchIn(source).map(_.group(1))
    yield s"$pkg.$suite"

  private val taggedSuites: Set[String] =
    Using
      .resource(Files.walk(TestSources))(_.iterator().asScala.filter(_.toString.endsWith("Spec.scala")).toList)
      .flatMap { path =>
        val source = Files.readString(path)
        if Tagged.findFirstIn(source).isDefined then suiteName(path, source) else None
      }
      .toSet

  private val namedByTheCommand: Set[String] =
    val build = Files.readString(Paths.get("build.sbt"))
    val start = build.indexOf("heapMeasurementTest := (Test / testOnly)")
    val block = if start < 0 then "" else build.substring(start, build.indexOf(".value", start))
    raw"com\.serenity\.[\w.]+Spec\b".r.findAllIn(block).toSet

  "Every suite with a heap-measurement test" should "be run by the heapMeasurementTest command" in {
    (taggedSuites -- namedByTheCommand).toList.sorted shouldBe Nil
  }

  "Every suite the heapMeasurementTest command runs" should "tag a test for it to run" in {
    namedByTheCommand should not be empty
    (namedByTheCommand -- taggedSuites).toList.sorted shouldBe Nil
  }
