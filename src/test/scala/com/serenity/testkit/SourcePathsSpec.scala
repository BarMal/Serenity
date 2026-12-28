package com.serenity.testkit

import java.nio.file.Paths

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SourcePathsSpec extends AnyFlatSpec with Matchers:

  "A source path" should "be joined with / when the file system separates names with Windows' \\" in {
    SourcePaths.slashed("com\\serenity\\input\\SystemClipboard.scala", "\\") shouldBe
      "com/serenity/input/SystemClipboard.scala"
  }

  it should "be left as it is where the separator is already /" in {
    SourcePaths.slashed("com/serenity/input/SystemClipboard.scala", "/") shouldBe
      "com/serenity/input/SystemClipboard.scala"
  }

  it should "be relative to the root it is read under" in {
    SourcePaths.relative(Paths.get("src", "main", "scala"), Paths.get("src", "main", "scala", "Main.scala")) shouldBe
      "Main.scala"
  }
