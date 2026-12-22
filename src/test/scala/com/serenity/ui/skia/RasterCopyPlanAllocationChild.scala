package com.serenity.ui.skia

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*
import scala.util.Random

import com.serenity.text.AllocationProbe
import com.serenity.ui.renderer.DeviceArea

/** What [[RasterCopyPlan.disjoint]] and the band-by-band merge it replaced allocate for a typing frame's squiggles,
  * measured in a JVM of its own with escape analysis off (#2785).
  *
  * The claim is about the algorithms. In the test JVM, which every suite shares, whether escape analysis removes an
  * allocation depends on what the JIT has seen and when it gets to the code, so either side's figure moved by a fifth
  * from run to run. Without escape analysis both figures are the same in every run.
  */
object RasterCopyPlanAllocationChild:

  private val Unsupported = "unsupported"

  val areas: List[DeviceArea] = DisjointAreas.runsOfSquiggles(Random(3), lines = 40, perLine = 32)

  def main(args: Array[String]): Unit =
    val measured =
      for
        before <- AllocationProbe.allocatedBytes(DisjointAreas.Reference.disjoint(areas))
        after  <- AllocationProbe.allocatedBytes(RasterCopyPlan.disjoint(areas))
      yield s"$before $after"
    System.out.println(measured.getOrElse(Unsupported))
    System.exit(0)

  /** The child's `(before, after)` in bytes; `None` on a JVM that cannot count per-thread allocation. */
  def measured(): Either[String, Option[(Long, Long)]] =
    testClasspath.toRight("build.sbt did not generate crash/test-classpath.txt").flatMap(run)

  private def run(classpath: String): Either[String, Option[(Long, Long)]] =
    val javaBin = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val process = new ProcessBuilder(
      List(
        javaBin,
        "-XX:+IgnoreUnrecognizedVMOptions",
        "-XX:-DoEscapeAnalysis",
        "-cp",
        classpath,
        getClass.getName.stripSuffix("$")
      ).asJava
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).linesIterator.toList
    val exited = process.waitFor(120, TimeUnit.SECONDS)
    if !exited then process.destroyForcibly()
    output.lastOption.map(_.trim.split(' ').toList) match
      case _ if !exited || process.exitValue() != 0 => Left(s"the measuring JVM did not finish cleanly: $output")
      case Some(List(Unsupported))                  => Right(None)
      case Some(List(before, after)) =>
        before.toLongOption.zip(after.toLongOption).map(Some(_)).toRight(s"unreadable measurement: $output")
      case _ => Left(s"unreadable measurement: $output")

  private def testClasspath: Option[String] =
    Option(getClass.getResourceAsStream("/crash/test-classpath.txt")).map(stream =>
      try new String(stream.readAllBytes(), StandardCharsets.UTF_8).trim
      finally stream.close()
    )
