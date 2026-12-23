package com.serenity.ui.fonts

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Layout and Skia resolve a logical family to the face they measure and draw with. That needs fontconfig's answer and
  * its list of installed families, not AWT's: neither draws with AWT, and the terminal UI resolves families without a
  * window. The child JVM runs with `-verbose:class`, which lists every class the resolution touched.
  */
class LogicalFamiliesWithoutAwtSpec extends AnyFlatSpec with Matchers:

  private val Forbidden = List("java.awt.", "sun.awt.", "javax.swing.", "org.jetbrains.skia.", "org.jetbrains.skiko.")

  "Resolving the logical families and listing the terminal's" should "load no AWT, Swing or Skia class" in {
    val javaBin = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val process = new ProcessBuilder(
      List(
        javaBin,
        "-Xshare:auto",
        "-verbose:class",
        "-cp",
        testClasspath,
        "com.serenity.ui.fonts.LogicalFamiliesChild"
      ).asJava
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).linesIterator.toList
    val exited = process.waitFor(120, TimeUnit.SECONDS)
    if !exited then process.destroyForcibly()

    exited shouldBe true
    process.exitValue() shouldBe 0
    output.count(_.startsWith("resolved ")) shouldBe LogicalFontFamilies.Logical.size
    output.count(_.startsWith("listed ")) shouldBe 1
    output.filter(line => Forbidden.exists(prefix => line.contains(s" $prefix") || line.contains(s"[$prefix"))) shouldBe
      Nil
  }

  private lazy val testClasspath: String =
    val stream = Option(getClass.getResourceAsStream("/crash/test-classpath.txt"))
      .getOrElse(fail("build.sbt did not generate crash/test-classpath.txt"))
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8).trim
    finally stream.close()
