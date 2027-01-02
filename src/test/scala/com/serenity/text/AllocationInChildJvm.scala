package com.serenity.text

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

/** Two figures measured in a JVM of its own with escape analysis off (#2785). In the test JVM, which every suite
  * shares, whether escape analysis removes an allocation depends on what the JIT has seen and when it gets to the code,
  * so a figure moved from run to run; without escape analysis it is the same in every run.
  *
  * `main` runs with the test classpath and prints `<first> <second>` on its last line, or [[Unsupported]].
  */
object AllocationInChildJvm:

  val Unsupported = "unsupported"

  /** What `main` printed, in bytes; `None` on a JVM that cannot count per-thread allocation. */
  def measured(main: String): Either[String, Option[(Long, Long)]] =
    testClasspath.toRight("build.sbt did not generate crash/test-classpath.txt").flatMap(run(main, _))

  /** What a child's `main` prints for `measured`, from the two probes it ran. */
  def report(first: Option[Long], second: Option[Long]): String =
    first.zip(second).fold(Unsupported)((a, b) => s"$a $b")

  private def run(main: String, classpath: String): Either[String, Option[(Long, Long)]] =
    val javaBin = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val process = new ProcessBuilder(
      List(javaBin, "-XX:+IgnoreUnrecognizedVMOptions", "-XX:-DoEscapeAnalysis", "-cp", classpath, main).asJava
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).linesIterator.toList
    val exited = process.waitFor(120, TimeUnit.SECONDS)
    if !exited then process.destroyForcibly()
    output.lastOption.map(_.trim.split(' ').toList) match
      case _ if !exited || process.exitValue() != 0 => Left(s"the measuring JVM did not finish cleanly: $output")
      case Some(List(Unsupported))                  => Right(None)
      case Some(List(first, second)) =>
        first.toLongOption.zip(second.toLongOption).map(Some(_)).toRight(s"unreadable measurement: $output")
      case _ => Left(s"unreadable measurement: $output")

  private def testClasspath: Option[String] =
    Option(getClass.getResourceAsStream("/crash/test-classpath.txt")).map(stream =>
      try new String(stream.readAllBytes(), StandardCharsets.UTF_8).trim
      finally stream.close()
    )
