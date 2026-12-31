package com.serenity.manuscript

import java.nio.file.Path

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4: a `manuscript.conf` that lists sources makes the editor's project, the same book export compiles. */
class ManuscriptProjectSpec extends AnyFlatSpec with Matchers:

  private val dir = Path.of("/books/night")

  "A manuscript project" should "list the included sources in order, resolved beside the conf" in {
    val conf =
      """sources = [{ path = "01-arrival.md" }, { path = "notes.md", exclude = true }, { path = "parts/02-night.docx" }]"""

    ManuscriptProject.fromConf(dir, conf) shouldBe Right(
      Some(ManuscriptProject(dir, List(dir.resolve("01-arrival.md"), dir.resolve("parts/02-night.docx"))))
    )
  }

  it should "normalise a source path that climbs out and back in" in {
    ManuscriptProject.fromConf(dir, """sources = [{ path = "../night/./01.md" }]""").map(_.map(_.sources)) shouldBe
      Right(Some(List(dir.resolve("01.md"))))
  }

  it should "be no project when the conf lists no included source" in {
    ManuscriptProject.fromConf(dir, """title = "The Long Night"""") shouldBe Right(None)
    ManuscriptProject.fromConf(dir, """sources = [{ path = "notes.md", exclude = true }]""") shouldBe Right(None)
  }

  it should "report a conf that does not decode" in {
    ManuscriptProject.fromConf(dir, """sources = "not a list"""").isLeft shouldBe true
  }

  it should "carry the book's word goal" in {
    ManuscriptProject
      .fromConf(
        dir,
        """goal = 120000
                                      |sources = [{ path = "01.md" }]""".stripMargin
      )
      .map(_.flatMap(_.goal)) shouldBe
      Right(Some(120000))
  }

  it should "have no goal when the conf sets none" in {
    ManuscriptProject.fromConf(dir, """sources = [{ path = "01.md" }]""").map(_.flatMap(_.goal)) shouldBe Right(None)
  }

  it should "refuse a goal that is not a positive number of words" in {
    ManuscriptProject
      .fromConf(
        dir,
        """goal = 0
                                      |sources = [{ path = "01.md" }]""".stripMargin
      )
      .isLeft shouldBe true
  }

  it should "carry the book's daily word goal" in {
    ManuscriptProject
      .fromConf(
        dir,
        """daily-goal = 1500
                                      |sources = [{ path = "01.md" }]""".stripMargin
      )
      .map(_.flatMap(_.dailyGoal)) shouldBe
      Right(Some(1500))
  }

  it should "refuse a daily goal that is not a positive number of words" in {
    ManuscriptProject
      .fromConf(
        dir,
        """daily-goal = -5
                                      |sources = [{ path = "01.md" }]""".stripMargin
      )
      .isLeft shouldBe true
  }

  it should "name the file it is read from" in {
    ManuscriptProject.confIn(dir) shouldBe dir.resolve("manuscript.conf")
  }
