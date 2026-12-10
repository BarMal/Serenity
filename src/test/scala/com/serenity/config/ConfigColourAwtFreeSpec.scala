package com.serenity.config

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Config colours are plain values: reading and writing them must not touch AWT, which the terminal UI never needs. The
  * child JVM runs with `-verbose:class`, which lists every class the config load touched.
  */
class ConfigColourAwtFreeSpec extends AnyFlatSpec with Matchers:

  private val Forbidden = List("java.awt.", "sun.awt.", "javax.swing.")

  final private case class ChildRun(exitCode: Int, output: List[String])

  private def runChild(): ChildRun =
    val javaBin = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val builder = new ProcessBuilder(
      List(
        javaBin,
        "-Xshare:auto",
        "-verbose:class",
        "-cp",
        testClasspath,
        "com.serenity.config.ConfigColourAwtFreeChild"
      ).asJava
    ).redirectErrorStream(true)
    val process = builder.start()
    val output  = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).linesIterator.toList
    val exited  = process.waitFor(120, TimeUnit.SECONDS)
    if !exited then process.destroyForcibly()
    ChildRun(if exited then process.exitValue() else -1, output)

  private def loadedAwt(run: ChildRun): List[String] =
    run.output.filter(line => Forbidden.exists(prefix => line.contains(s" $prefix") || line.contains(s"[$prefix")))

  "Loading and saving status-line colours" should "round-trip them without loading any AWT or Swing class" in {
    val run = runChild()
    run.exitCode shouldBe 0
    run.output should contain("colours #11223344 #A0B0C0")
    run.output should contain("round trip kept")
    loadedAwt(run) shouldBe Nil
  }

  private lazy val testClasspath: String =
    val stream = Option(getClass.getResourceAsStream("/crash/test-classpath.txt"))
      .getOrElse(fail("build.sbt did not generate crash/test-classpath.txt"))
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8).trim
    finally stream.close()
