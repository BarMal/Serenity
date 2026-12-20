package com.serenity.ui.renderer

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The renderer hands colours and rects across its seam as `RenderColor` and `PixelRect`, so a window system that is
  * not AWT (the SDL3 host, #2380) plugs in without one. The compiled bytecode is read rather than the source, so a
  * fully-qualified name, an import in braces or a type the compiler inferred is caught as well. A `BufferedImage` still
  * crosses the seam for the raster present path and is not checked here.
  */
class RendererValuesWithoutAwtSpec extends AnyFlatSpec with Matchers:

  private lazy val compiledMain: Path =
    Paths.get(classOf[RenderTarget].getProtectionDomain.getCodeSource.getLocation.toURI)

  private def classFilesUnder(pkg: String): List[Path] =
    val dir = compiledMain.resolve("com/serenity").resolve(pkg)
    Using.resource(Files.walk(dir))(_.iterator.asScala.filter(_.toString.endsWith(".class")).toList)

  private def naming(pkg: String, awtNames: List[String]): List[String] =
    val needles = awtNames.map(_.getBytes(StandardCharsets.US_ASCII))
    classFilesUnder(pkg)
      .filter { file =>
        val bytes = Files.readAllBytes(file)
        needles.exists(needle => bytes.indices.exists(start => bytes.startsWith(needle, start)))
      }
      .map(file => compiledMain.relativize(file).toString)

  "The classes compiled from ui/renderer" should "name no AWT colour, rect or geometry" in {
    classFilesUnder("ui/renderer") should not be empty
    naming("ui/renderer", List("java/awt/Color", "java/awt/Rectangle", "java/awt/geom/")) shouldBe Nil
  }

  "The classes compiled from ui/skia" should "name no AWT colour" in {
    classFilesUnder("ui/skia") should not be empty
    naming("ui/skia", List("java/awt/Color")) shouldBe Nil
  }
