package com.serenity.perf

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

/** The footprint figures [[FootprintBenchmarksSpec]] checks, measured in a JVM of its own.
  *
  * A retained figure is the used heap after a build less the used heap before it. In the test JVM every other suite's
  * objects come and go between those two readings: beside the other perf, testkit and state manager suites a 4 MB array
  * read 3.79 and 4.85 MB, and a 1.3 MB document read 0. Here the heap holds only what the scenarios build, so the
  * figures do not depend on what else is running.
  */
object FootprintChild:

  /** Each scenario's retained bytes, the first scenario's CSV row, and what a held 4,000,000-byte array retains. */
  final case class Measured(retained: Map[String, Long], firstRow: String, heldArrayBytes: Long)

  private val Retained  = "retained"
  private val FirstRow  = "first-row"
  private val HeldArray = "held-array"

  def main(args: Array[String]): Unit =
    BenchmarkMain.run:
      val held = HeapFootprint.retainedBytes { () =>
        val _ = Array.fill(200)(new Array[Byte](1_000))
        new Array[Byte](4_000_000)
      }
      System.out.println(s"$HeldArray\t$held")
      FootprintBenchmarks.scenarios.zipWithIndex.foreach { (scenario, index) =>
        val result = FootprintBenchmarks.measure(scenario)
        if index == 0 then System.out.println(s"$FirstRow\t${BenchmarkRunner.csvRow(result)}")
        result.retainedBytes.foreach(bytes => System.out.println(s"$Retained\t${scenario.name}\t$bytes"))
      }
    System.exit(0)

  /** Runs the measurements in a new JVM on the test class path, or says why it could not. */
  def measured(): Either[String, Measured] =
    testClasspath.toRight("build.sbt did not generate crash/test-classpath.txt").flatMap(run)

  private def run(classpath: String): Either[String, Measured] =
    val javaBin = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val process = new ProcessBuilder(
      List(
        javaBin,
        "-Xss16m",
        "-Xmx2g",
        "--enable-native-access=ALL-UNNAMED",
        "-cp",
        classpath,
        getClass.getName.stripSuffix("$")
      ).asJava
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).linesIterator.toList
    val exited = process.waitFor(600, TimeUnit.SECONDS)
    if !exited then process.destroyForcibly()
    if !exited || process.exitValue() != 0 then Left(s"the measuring JVM did not finish cleanly: $output")
    else parse(output).toRight(s"unreadable measurement: $output")

  private def parse(output: List[String]): Option[Measured] =
    val fields = output.map(_.split('\t').toList)
    for
      held     <- fields.collectFirst { case List(HeldArray, bytes) => bytes }.flatMap(_.toLongOption)
      firstRow <- fields.collectFirst { case List(FirstRow, row) => row }
      retained = fields.collect { case List(Retained, name, bytes) => bytes.toLongOption.map(name -> _) }
      if retained.nonEmpty && retained.forall(_.isDefined)
    yield Measured(retained.flatten.toMap, firstRow, held)

  private def testClasspath: Option[String] =
    Option(getClass.getResourceAsStream("/crash/test-classpath.txt")).map(stream =>
      try new String(stream.readAllBytes(), StandardCharsets.UTF_8).trim
      finally stream.close()
    )
