package com.serenity.build

import java.io.{OutputStream, OutputStreamWriter, PrintWriter}
import java.nio.file.Path

import org.scalafmt.interfaces.{RepositoryCredential, Scalafmt, ScalafmtReporter}

import scala.collection.mutable.ListBuffer
import scala.util.control.NonFatal

/** Resolves the scalafmt core that `.scalafmt.conf` names the way sbt-scalafmt does before it first formats: through
  * scalafmt-dynamic, with its own coursier, apart from sbt (#2464).
  *
  * Run on every CI build load, so whichever job saves the sbt cache saves what formatting needs. Resolving the core with
  * sbt's own update is not the same: sbt pins scala-reflect to its own 2.12 version, so the scala-reflect 2.12.18 POM
  * the core declares, which scalafmt-dynamic reads, never reached the cache, and a Style run on a runner Maven Central
  * was refusing failed to download it on every attempt.
  */
object ScalafmtWarmup {

  def run(
      loader: ClassLoader,
      config: Path,
      repositories: Seq[String],
      credentials: Seq[RepositoryCredential]
  ): Either[String, Unit] = {
    val errors = ListBuffer.empty[String]
    val reporter = new ScalafmtReporter {
      def error(file: Path, message: String): Unit                       = errors += message
      def error(file: Path, e: Throwable): Unit                          = errors += causes(e)
      override def error(file: Path, message: String, e: Throwable): Unit = errors += s"$message: ${causes(e)}"
      def excluded(file: Path): Unit                                     = ()
      def parsedConfig(config: Path, scalafmtVersion: String): Unit      = ()
      def downloadWriter(): PrintWriter                                  = new PrintWriter(OutputStream.nullOutputStream())
      def downloadOutputStreamWriter(): OutputStreamWriter =
        new OutputStreamWriter(OutputStream.nullOutputStream())
    }
    // scalafmt-dynamic throws a download failure out of format() as well as reporting it.
    try {
      Scalafmt
        .create(loader)
        .withReporter(reporter)
        .withMavenRepositories(repositories: _*)
        .withRepositoryCredentials(credentials: _*)
        .format(config, config.resolveSibling("ScalafmtWarmup.scala"), "object ScalafmtWarmup\n")
    } catch {
      case NonFatal(e) => errors += causes(e)
    }
    // ci/sbt/retry-on-fetch-failure.sh reruns a failed command whose output says "failed to download". This message
    // is only a warning the command goes on without, so it must not make a real test failure run four times.
    if (errors.isEmpty) Right(()) else Left(errors.mkString("; ").replace("failed to download", "could not download"))
  }

  private def causes(e: Throwable): String =
    Iterator.iterate(e)(_.getCause).takeWhile(_ != null).map(t => s"${t.getClass.getSimpleName}: ${t.getMessage}").mkString(" <- ")
}
