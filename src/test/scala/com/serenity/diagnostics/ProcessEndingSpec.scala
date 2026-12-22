package com.serenity.diagnostics

import java.nio.file.{Files, Paths}
import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.unsafe.implicits.global
import cats.effect.{ExitCode, IO}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ProcessEndingSpec extends AnyFlatSpec with Matchers:

  final private class Steps:
    private val seen      = new ConcurrentLinkedQueue[String]()
    val release: IO[Unit] = IO(seen.add("release")).void
    val end: Int => Unit  = code => seen.add(s"end $code")
    def all: List[String] = seen.asScala.toList

  "Ending a finished run natively" should "release the outputs, then end the process with the run's code" in {
    val steps = new Steps
    ProcessEnding.natively(IO.pure(ExitCode(3)), steps.release, steps.end).unsafeRunSync()
    steps.all shouldBe List("release", "end 3")
  }

  "Ending a cancelled run natively" should
    "release the outputs, then end the process with the exit code a SIGTERM gives" in {
      val steps = new Steps
      val program =
        for
          fiber <- ProcessEnding.natively(IO.never[ExitCode], steps.release, steps.end).start
          _     <- IO.sleep(50.millis)
          _     <- fiber.cancel
        yield ()
      program.unsafeRunSync()
      steps.all shouldBe List("release", s"end ${ProcessEnding.SignalledExitCode}")
    }

  "The exit code a SIGTERM gives" should "be the JVM's own: 128 plus the signal's number" in {
    ProcessEnding.SignalledExitCode shouldBe 128 + 15
  }

  "Main" should "end the editor's launch natively, so libc's exit handlers never run after it (#2507)" in {
    val main = Files.readString(Paths.get("src", "main", "scala", "Main.scala"))
    main should include("ProcessEnding.natively(")
  }

  "The native exit" should "leave the JVM's own exit to write what a training or archiving run asked of it" in {
    def options(set: (String, String)*): String => Option[String] = set.toMap.get
    NativeExit.writesAtExit(options("AOTMode" -> "record")) shouldBe true
    NativeExit.writesAtExit(options("AOTMode" -> "auto", "AOTCacheOutput" -> "app.aot")) shouldBe true
    NativeExit.writesAtExit(options("ArchiveClassesAtExit" -> "app.jsa")) shouldBe true
    NativeExit.writesAtExit(options("AOTMode" -> "auto", "AOTCacheOutput" -> "", "ArchiveClassesAtExit" -> "")) shouldBe
      false
    NativeExit.writesAtExit(options()) shouldBe false
  }
