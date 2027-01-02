package com.serenity.testkit

import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A spec that starts the app in another JVM puts that app's window on the display the specs share, where every spec
  * taking a screen capture sees it. [[DisplayExclusive]] is a lock in this JVM, so it keeps the child's window out of
  * their captures only while the launching spec holds it until the child is done: a train failed when one capture
  * caught the child's start page instead of the spec's own window (#3233). A headless child opens no window.
  */
final class GuiChildDisplaySpec extends AnyFlatSpec with Matchers:

  private val Tests = Paths.get("src", "test", "scala")

  private def sources: List[(String, String)] =
    Using
      .resource(Files.walk(Tests))(_.iterator().asScala.filter(_.toString.endsWith(".scala")).toList.sorted)
      .map(path => SourcePaths.relative(Tests, path) -> Files.readString(path))

  "A spec that launches the app in another JVM" should "hold the display while the child runs, unless it is headless" in {
    GuiChildDisplaySpec.unheldLaunches(sources) shouldBe Nil
  }

  private val launcher = "object AppChild:\n  def main(args: Array[String]): Unit = Main.main(args)\n"

  private def launching(main: String, extra: String*): String =
    (List("new ProcessBuilder(", "javaBin", "\"-cp\"", "classpath", s"\"$main\"") ++ extra.map(arg => s"\"$arg\""))
      .mkString("", ", ", ")")

  "The display guard" should "flag a launch of the app's Main that is neither headless nor holding the display" in {
    GuiChildDisplaySpec.unheldLaunches(List("Spec.scala" -> launching("Main"))) shouldBe List("Spec.scala")
  }

  it should "flag a launch of a child that runs the app's Main, though it names no --gui" in {
    GuiChildDisplaySpec.unheldLaunches(
      List("AppChild.scala" -> launcher, "Spec.scala" -> launching("AppChild", "--smoke-test"))
    ) shouldBe List("Spec.scala")
  }

  it should "pass an app launch that is headless or holds the display" in {
    GuiChildDisplaySpec.unheldLaunches(
      List(
        "AppChild.scala" -> launcher,
        "Headless.scala" -> launching("Main", "-Djava.awt.headless=true"),
        "Held.scala"     -> s"DisplayExclusive:\n  ${launching("AppChild")}"
      )
    ) shouldBe Nil
  }

  it should "pass another JVM that does not run the app" in {
    GuiChildDisplaySpec.unheldLaunches(List("Spec.scala" -> launching("AllocationChild"))) shouldBe Nil
  }

object GuiChildDisplaySpec:

  private val ObjectName = """object\s+(\w+)""".r

  /** The sources that start the app in another JVM without holding [[DisplayExclusive]]: with `--gui`, or by running
    * `Main` itself or a child whose `main` runs it, unless that JVM is headless. The app opens a window whether or not
    * it is asked to, so naming no `--gui` does not keep its start page off the display.
    */
  def unheldLaunches(sources: List[(String, String)]): List[String] =
    val launchers = "Main" :: sources.collect {
      case (_, source) if source.contains("Main.main(") => ObjectName.findAllMatchIn(source).map(_.group(1)).toList
    }.flatten
    def launchesApp(source: String): Boolean =
      source.contains("\"--gui\"") ||
        (launchers.exists(name => source.contains(s"\"$name\"")) && !source.contains("-Djava.awt.headless=true"))
    sources.collect {
      case (path, source)
          if source.contains("new ProcessBuilder(") && launchesApp(source) && !source.contains("DisplayExclusive") =>
        path
    }
