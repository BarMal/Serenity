package com.serenity.app

import java.nio.file.Files

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TrialDocumentSpec extends AnyFlatSpec with Matchers:

  "TrialDocument" should "give a long document of lines that all differ, so every page looks different once scrolled" in
    TrialDocument.resource
      .use { path =>
        cats.effect.IO {
          val lines = Files.readAllLines(path).toArray.toList.map(String.valueOf)
          lines.size should be >= 3000
          lines.distinct.size shouldBe lines.size
          lines.forall(_.nonEmpty) shouldBe true
        }
      }
      .unsafeRunSync()

  it should "remove the file when the trial is over" in {
    val path = TrialDocument.resource.use(path => cats.effect.IO.pure(path)).unsafeRunSync()
    Files.exists(path) shouldBe false
  }

  it should "keep the document in a folder of its own, and remove that folder with it" in {
    val (path, folderDuring) =
      TrialDocument.resource.use(path => cats.effect.IO.pure((path, Files.isDirectory(path.getParent)))).unsafeRunSync()
    folderDuring shouldBe true
    path.getParent should not be java.nio.file.Path.of(System.getProperty("java.io.tmpdir"))
    Files.exists(path.getParent) shouldBe false
  }

  private val trial = LaunchOptions(safeMode = true, rendererTrial = Some(RendererChoice.Candidate.LayerImage))

  "TrialDocument.opensFor" should "give a trial with nothing to open the generated document, kept for the launch (#3044)" in {
    val (opened, during) =
      TrialDocument
        .opensFor(trial)
        .use(paths => cats.effect.IO((paths, paths.map(path => Files.readAllLines(path).size))))
        .unsafeRunSync()
    during.size shouldBe 1
    during.forall(_ >= 3000) shouldBe true
    opened.forall(path => !Files.exists(path)) shouldBe true
  }

  it should "open what a trial was given, and generate nothing" in {
    val asked = List(java.nio.file.Path.of("/tmp/a-long-file.scala"))
    TrialDocument.opensFor(trial.copy(openPaths = asked)).use(cats.effect.IO.pure).unsafeRunSync() shouldBe asked
  }

  it should "leave a launch that is not a trial as it was" in {
    TrialDocument.opensFor(LaunchOptions()).use(cats.effect.IO.pure).unsafeRunSync() shouldBe Nil
  }
