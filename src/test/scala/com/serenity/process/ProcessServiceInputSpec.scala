package com.serenity.process

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.testkit.RecordingLogger
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a short command run through the service can be given: its input, its environment, and whether its output is
  * waited for. POSIX only, as the other real-process specs are.
  */
class ProcessServiceInputSpec extends AnyFlatSpec with Matchers:

  private val posix = !System.getProperty("os.name", "").toLowerCase.contains("windows")

  private val owner = ProcessOwner("input-spec")

  private def run(spec: ProcessSpec, timeout: FiniteDuration = 10.seconds): Option[ProcessResult] =
    (for
      logger  <- RecordingLogger.create
      service <- ProcessService.create(ProcessLauncher.system)(using logger)
      result  <- service.run(spec, timeout)
    yield result).unsafeRunSync()

  "A run" should "feed the command the input it is given, as UTF-8" in {
    assume(posix, "POSIX shell commands")
    run(ProcessSpec(List("cat"), owner, stdin = Some("héllo wörld ✓"))) shouldBe Some(ProcessResult(0, "héllo wörld ✓"))
  }

  it should "add the environment it names" in {
    assume(posix, "POSIX shell commands")
    run(ProcessSpec(List("sh", "-c", "printf %s \"$LC_CTYPE\""), owner, environment = Map("LC_CTYPE" -> "UTF-8"))) shouldBe
      Some(ProcessResult(0, "UTF-8"))
  }

  it should "not wait on output it discards, which a child left behind may hold open" in {
    assume(posix, "POSIX shell commands")
    // The shape of `xclip`, which leaves a child serving the selection with the command's stdout still open.
    val leavesAChild = List("sh", "-c", "sleep 5 & exit 0")

    run(ProcessSpec(leavesAChild, owner, output = OutputHandling.Discard), timeout = 2.seconds) shouldBe
      Some(ProcessResult(0, ""))
  }
