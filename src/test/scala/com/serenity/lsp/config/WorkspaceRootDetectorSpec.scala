package com.serenity.lsp.config

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A workspace root is compared, trusted and handed to a language server as a path, so it has to be the same path
  * however the file inside it was spelled (#2570 item 11).
  */
class WorkspaceRootDetectorSpec extends AnyFlatSpec with Matchers:

  private def inProject[A](body: (Path, Path) => A): A =
    val base = Files.createTempDirectory("workspace-root-detector").toRealPath()
    try
      val project = Files.createDirectories(base.resolve("bench").resolve("Serenity"))
      Files.createFile(project.resolve("build.sbt"))
      val sourceDirectory = Files.createDirectories(project.resolve("src"))
      Files.createFile(sourceDirectory.resolve("Main.scala"))
      body(base, project)
    finally
      val walk = Files.walk(base)
      try walk.sorted(java.util.Comparator.reverseOrder[Path]()).forEach(path => Files.delete(path))
      finally walk.close()

  "WorkspaceRootDetector" should "find the same root for a file path with a '.' segment as for the clean one" in {
    inProject { (base, project) =>
      val clean      = project.resolve("src").resolve("Main.scala").toString
      val withDotDir = s"${base.toString}/./bench/Serenity/src/Main.scala"

      val fromClean = WorkspaceRootDetector.detect(clean, LanguageId.Scala).unsafeRunSync()
      val fromDot   = WorkspaceRootDetector.detect(withDotDir, LanguageId.Scala).unsafeRunSync()

      fromClean shouldBe Some(project)
      fromDot shouldBe Some(project)
    }
  }
