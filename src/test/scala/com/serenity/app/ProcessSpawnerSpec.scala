package com.serenity.app

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.app.RendererChoice.Candidate
import com.serenity.process.{ProcessLauncher, ProcessService}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

class ProcessSpawnerSpec extends AnyFlatSpec with Matchers:

  private val runtime = ProcessSpawner.Runtime(
    java = "/opt/jdk/bin/java",
    jvmArguments = List("-Xmx6g", "--enable-native-access=ALL-UNNAMED"),
    classPath = "/opt/serenity/Serenity.jar",
    mainClass = "Main"
  )

  private val document = Path.of("/tmp/serenity-trial-doc.txt")

  "ProcessSpawner.command" should "start the same java with the same JVM flags and class path, in safe mode, on the trial document" in {
    val command = ProcessSpawner.command(runtime, Candidate.SkiaRaster, document)
    command.take(3) shouldBe List("/opt/jdk/bin/java", "-Xmx6g", "--enable-native-access=ALL-UNNAMED")
    command should contain inOrder ("-cp", "/opt/serenity/Serenity.jar", "Main")
    command.dropWhile(_ != "Main").drop(1) shouldBe
      List(
        "--safe-mode",
        "--renderer=skia-raster",
        "--renderer-trial=skia-raster",
        "--open",
        document.toString
      )
  }

  it should "choose the layer's image frames explicitly for layer+image, so a changed default cannot change what is measured" in {
    val command = ProcessSpawner.command(runtime, Candidate.LayerImage, document)
    command should contain("-Dserenity.skia.layerFrames=image")
    command should contain("--renderer=skia")
    command should contain("--renderer-trial=layer+image")
  }

  it should "choose the layer's picture frames for layer+picture" in {
    val command = ProcessSpawner.command(runtime, Candidate.LayerPicture, document)
    command should contain("-Dserenity.skia.layerFrames=picture")
    command should contain("--renderer-trial=layer+picture")
  }

  it should "put no frame property on the raster surface, which has no frame form to choose" in {
    ProcessSpawner
      .command(runtime, Candidate.SkiaRaster, document)
      .exists(_.startsWith("-Dserenity.skia.layerFrames")) shouldBe false
  }

  private val service: ProcessService =
    ProcessService.create(ProcessLauncher.system)(using NoOpLogger[IO]).unsafeRunSync()

  private def spawner(command: List[String], timeout: FiniteDuration) = ProcessSpawner(service, _ => command, timeout)

  /** A child that runs this JDK on a one-file Java program, so it behaves the same on every OS. A shell would not: on a
    * Windows runner the first `bash` on the path is WSL's launcher, which prints that no distribution is installed.
    */
  private def javaChild(name: String, body: String): List[String] =
    val source = TestTemp.directory("process-spawner-child").resolve(s"$name.java")
    Files.writeString(
      source,
      s"public class $name { public static void main(String[] args) throws Exception { $body } }"
    )
    List(ProcessSpawner.currentRuntime.java, source.toString)

  "ProcessSpawner" should "answer what the child printed" in {
    val text = spawner(
      javaChild("PrintsTwoLines", """System.out.println("one"); System.out.println("two");"""),
      30.seconds
    ).run(Candidate.SkiaRaster).unsafeRunSync()
    text should (include("one") and include("two"))
  }

  it should "fail, and stop the child, when it outlives its timeout" in {
    val started = System.nanoTime()
    val outcome = spawner(javaChild("OutlivesItsTimeout", "Thread.sleep(60_000);"), 1.second)
      .run(Candidate.SkiaRaster)
      .attempt
      .unsafeRunSync()
    outcome.left.map(_.getMessage).left.getOrElse("") should include("did not finish")
    ((System.nanoTime() - started) / 1_000_000_000L) should be < 30L
  }

  it should "fail when the child cannot be started, so the coordinator counts a failed trial" in {
    spawner(List("/nonexistent/serenity-java"), 5.seconds)
      .run(Candidate.SkiaRaster)
      .attempt
      .unsafeRunSync()
      .isLeft shouldBe true
  }
