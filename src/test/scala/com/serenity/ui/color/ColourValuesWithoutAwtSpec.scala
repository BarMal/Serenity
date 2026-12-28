package com.serenity.ui.color

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import com.serenity.config.AppConfig
import com.serenity.testkit.SourcePaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Config, session, theme and terminal colours, and the colour type itself, are `RenderColor`s, so the classes compiled
  * from those packages name no `java.awt.Color`. The compiled bytecode is read rather than the source, so a
  * fully-qualified name, an import in braces or a type the compiler inferred is caught as well.
  */
class ColourValuesWithoutAwtSpec extends AnyFlatSpec with Matchers:

  private val AwtColour = "java/awt/Color".getBytes(StandardCharsets.US_ASCII)

  private val Packages = List("config", "session", "ui/color", "ui/theme", "ui/tui")

  private lazy val compiledMain: Path =
    Paths.get(classOf[AppConfig].getProtectionDomain.getCodeSource.getLocation.toURI)

  private def classFilesUnder(pkg: String): List[Path] =
    val dir = compiledMain.resolve("com/serenity").resolve(pkg)
    Using.resource(Files.walk(dir))(_.iterator.asScala.filter(_.toString.endsWith(".class")).toList)

  private def names(bytes: Array[Byte], needle: Array[Byte]): Boolean =
    bytes.indices.exists(start => bytes.startsWith(needle, start))

  "The main classes" should "be compiled to a directory this spec can read" in {
    Files.isDirectory(compiledMain) shouldBe true
  }

  Packages.foreach { pkg =>
    s"The classes compiled from $pkg" should "name no java.awt.Color" in {
      val classes = classFilesUnder(pkg)
      classes should not be empty
      classes
        .filter(file => names(Files.readAllBytes(file), AwtColour))
        .map(file => SourcePaths.relative(compiledMain, file)) shouldBe Nil
    }
  }
