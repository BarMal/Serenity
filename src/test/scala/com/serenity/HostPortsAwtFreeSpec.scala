package com.serenity

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import com.serenity.testkit.SourcePaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The ports a window system implements, and what they name, carry no AWT or Swing type (#2660), so a host other than
  * Swing's can provide them.
  */
final class HostPortsAwtFreeSpec extends AnyFlatSpec with Matchers:

  private val Main = Paths.get("src", "main", "scala", "com", "serenity")

  private def scalaFilesIn(directory: Path): List[Path] =
    Using.resource(Files.walk(directory))(_.iterator().asScala.filter(_.toString.endsWith(".scala")).toList.sorted)

  private val portFiles: List[Path] =
    scalaFilesIn(Main.resolve("ui/host")) ++
      List("FileDropHandler", "UriList", "ImeDiagnostics").map(name => Main.resolve(s"input/$name.scala"))

  private def awtUsers(files: List[Path]): List[String] =
    files
      .filter(path => """\b(java\.awt|javax\.swing)\b""".r.findFirstIn(Files.readString(path)).isDefined)
      .map(path => SourcePaths.relative(Main, path))

  "The window-host ports" should "name no AWT or Swing type" in {
    portFiles.foreach(path => withClue(s"$path: ")(Files.exists(path) shouldBe true))
    awtUsers(portFiles) shouldBe Nil
  }

  /** The system clipboard leaves AWT with #2966, which needs a Windows proof; until then it is the one exception. */
  private val inputAwtExceptions: Set[String] = Set("input/SystemClipboard.scala")

  "The input package" should "name no AWT or Swing type: what only the Swing host uses lives in the host" in {
    awtUsers(scalaFilesIn(Main.resolve("input"))).filterNot(inputAwtExceptions) shouldBe Nil
  }
