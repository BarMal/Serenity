package com.serenity.testkit

import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A spec that starts the app with `--gui` in another JVM puts that app's window on the display the specs share, where
  * every spec taking a screen capture sees it. [[DisplayExclusive]] is a lock in this JVM, so it keeps the child's
  * window out of their captures only while the launching spec holds it until the child is done: a train failed when one
  * capture caught the child's start page instead of the spec's own window.
  */
final class GuiChildDisplaySpec extends AnyFlatSpec with Matchers:

  private val Tests = Paths.get("src", "test", "scala")

  private def sources: List[(String, String)] =
    Using
      .resource(Files.walk(Tests))(_.iterator().asScala.filter(_.toString.endsWith(".scala")).toList.sorted)
      .map(path => SourcePaths.relative(Tests, path) -> Files.readString(path))

  "A spec that launches the app with --gui in another JVM" should "hold the display while the child runs" in {
    sources.collect {
      case (path, source)
          if source.contains("new ProcessBuilder(") && source.contains("\"--gui\"") &&
            !source.contains("DisplayExclusive") =>
        path
    } shouldBe Nil
  }
