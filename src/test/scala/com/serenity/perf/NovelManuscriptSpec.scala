package com.serenity.perf

import com.serenity.rope.{Balance, Rope}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The novel-length manuscript the `novel.` rows open, type into and page through, and that later work reuses as a
  * corpus of a writer's punctuation: its shape is part of what those rows measure, so it is pinned here.
  */
class NovelManuscriptSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private lazy val text  = NovelManuscript.markdown
  private lazy val lines = text.linesIterator.toVector

  "The manuscript" should "run to about 120,000 words, as the editor counts them" in {
    Rope(text).wordCount.toDouble shouldBe 120_000.0 +- 2_400.0
  }

  it should "have 30 chapters, each headed and split into two or three scenes" in {
    val chapters = lines.filter(_.startsWith("# "))
    chapters should have size NovelManuscript.Chapters.toLong
    chapters.headOption shouldBe Some(NovelManuscript.chapterHeading(1))
    val scenesPerChapter = lines
      .foldLeft(Vector.empty[Int]) { (counts, line) =>
        if line.startsWith("# ") then counts :+ 0
        else if line.startsWith("## ") then counts.dropRight(1) :+ counts.lastOption.fold(1)(_ + 1)
        else counts
      }
    all(scenesPerChapter) should (be >= 2 and be <= 3)
  }

  it should "hold each paragraph on one line, with a blank line between paragraphs" in
    lines.sliding(2).foreach {
      case Vector(first, second) =>
        withClue(s"'${first.take(40)}' then '${second.take(40)}': ")((first.isEmpty || second.isEmpty) shouldBe true)
      case _ => ()
    }

  it should "write a novelist's punctuation" in
    Seq("“", "”", "‘", "’", "—", "–", "…", "*", "don’t", "don't", "rock’n’roll", "rock'n'roll").foreach { mark =>
      withClue(s"$mark: ")(text should include(mark))
    }

  it should "close every double quote it opens" in {
    text.count(_ == '“') shouldBe text.count(_ == '”')
    lines.filterNot(_.isEmpty).foreach { line =>
      withClue(s"${line.take(60)}: ")(line.count(_ == '“') shouldBe line.count(_ == '”'))
    }
  }

  it should "leave a misspelling about every 400 words" in {
    val words = Rope(text).wordCount
    NovelManuscript.misspellings.toDouble shouldBe (words / 400.0) +- (words / 4_000.0)
  }

  it should "be the same text every time it is written" in {
    NovelManuscript.write() shouldBe text
  }

  "Declaring the performance suite" should "read no manuscript, as no row has run" in {
    val before = NovelManuscript.timesRead
    val _      = PerformanceBenchmarks.names
    NovelManuscript.timesRead shouldBe before
  }
