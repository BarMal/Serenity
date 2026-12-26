package com.serenity.config

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The settings reference a user reads, `docs/user/config-reference.md`, is generated from the same layout that writes
  * `config.conf`, so a key cannot be added, renamed or given a new default without the reference following (#2029).
  */
class ConfigReferenceSpec extends AnyFlatSpec with Matchers:

  private val referencePath = Paths.get("docs/user/config-reference.md")

  // The same pinning as ConfigDefaultsSpec: hotkey defaults depend on the running OS, the committed file on one.
  private val canonicalDefault = AppConfig.default.withHotkeyConfig(HotkeyConfig.forOs("linux"))

  "the generated settings reference" should "match what the app ships with" in {
    val expected = ConfigReference.render(canonicalDefault, "linux")
    val actual   = Files.readString(referencePath, StandardCharsets.UTF_8)

    withClue(s"$referencePath is out of date. ${ConfigReference.Regenerate} ")(actual shouldBe expected)
  }

  "every setting the file writes" should "say what it does" in {
    ConfigRegistry.writtenKeys.filter(key => ConfigFileFormat.docFor(key).forall(_.isBlank)) shouldBe Nil
  }

  "every group of settings" should "say what it holds" in {
    ConfigFileFormat.groupDocs.filter((_, doc) => doc.isBlank).map(_._1) shouldBe Nil
  }

  "the reference" should "list every setting the file writes, with its default" in {
    val reference = ConfigReference.render(canonicalDefault, "linux")
    ConfigRegistry.writtenKeys.filterNot(key => reference.contains(s"| `$key` |")) shouldBe Nil
  }

  "the README and the user guide" should "link the reference" in {
    Files.readString(Paths.get("README.md"), StandardCharsets.UTF_8) should include("(docs/user/config-reference.md)")
    val guidePages = Files.list(Paths.get("docs/user")).iterator().asScala.toList.filterNot(_ == referencePath)
    guidePages.filter(page => read(page).contains("(config-reference.md)")) should not be empty
  }

  private def read(path: Path): String = Files.readString(path, StandardCharsets.UTF_8)
