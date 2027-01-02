package com.serenity

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import com.serenity.testkit.SourcePaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** ScalaTest's `assert` and `assume` report the values they were given, so `assume(sys.env.contains("X"))` printed the
  * runner's whole environment to the test log each time it cancelled, and CI logs of this repository are public. A spec
  * names the one variable it needs, through `sys.env.get`, and never hands an assertion the environment itself.
  */
final class SpecsPrintNoEnvironmentSpec extends AnyFlatSpec with Matchers:

  private val Specs = Paths.get("src", "test", "scala")

  // An assertion given the environment map, or the whole of System.getenv(), rather than one variable of it.
  private val WholeEnvironment = """\b(assert|assume|assertResult)\(\s*(sys\.env(?!\.get\()|System\.getenv\(\s*\))""".r

  // This spec spells the forbidden forms out to test its own pattern.
  private val Self = "SpecsPrintNoEnvironmentSpec.scala"

  private def sources: List[Path] =
    Using.resource(Files.walk(Specs))(
      _.iterator().asScala.filter(path => path.toString.endsWith(".scala") && !path.endsWith(Self)).toList.sorted
    )

  private def offending: List[String] =
    sources.flatMap { path =>
      Files.readAllLines(path).asScala.zipWithIndex.collect {
        case (line, index) if WholeEnvironment.findFirstIn(line).isDefined =>
          s"${SourcePaths.relative(Specs, path)}:${index + 1}"
      }
    }

  "Specs" should "give an assertion one environment variable, never the whole environment" in {
    offending shouldBe Nil
  }

  "The check" should "catch the environment handed to an assumption whole, and let one variable through" in {
    WholeEnvironment.findFirstIn("""assume(sys.env.contains("WAYLAND_DISPLAY"), "no compositor")""") shouldBe defined
    WholeEnvironment.findFirstIn("""assert(System.getenv().containsKey("X"))""") shouldBe defined
    WholeEnvironment.findFirstIn("""assume(sys.env.get("WAYLAND_DISPLAY").isDefined, "no compositor")""") shouldBe empty
  }
