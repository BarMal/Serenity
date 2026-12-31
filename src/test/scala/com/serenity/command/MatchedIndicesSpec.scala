package com.serenity.command

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The characters of a label a query matched, found by the same tiers that ranked it
  * ([[CommandRunnerSearch.fuzzyScore]]), so the palette can underline what the search actually used, and nothing when
  * the label is not what matched.
  */
class MatchedIndicesSpec extends AnyFlatSpec with Matchers:

  private def matched(term: String, label: String): Vector[Int] = CommandRunnerSearch.matchedIndices(term, label)

  "matchedIndices" should "mark a prefix" in {
    matched("sa", "Save") shouldBe Vector(0, 1)
  }

  it should "mark the whole label on an exact match, whatever the case" in {
    matched("SAVE", "Save") shouldBe Vector(0, 1, 2, 3)
  }

  it should "mark the first contiguous run of a substring match" in {
    matched("as", "Save As") shouldBe Vector(5, 6)
  }

  it should "mark the characters a scattered subsequence used, taken as early as the scorer takes them" in {
    matched("tln", "Toggle Line Numbers") shouldBe Vector(0, 4, 9)
  }

  it should "mark every word of a reordered query, as the per-word fallback matched them" in {
    matched("line toggle", "Toggle Line Numbers") shouldBe Vector(0, 1, 2, 3, 4, 5, 7, 8, 9, 10)
  }

  it should "mark nothing when the label is not what matched" in {
    matched("current file", "Save") shouldBe empty
  }

  it should "mark nothing for an empty or blank query" in {
    matched("", "Save") shouldBe empty
    matched("   ", "Save") shouldBe empty
  }

  it should "mark something exactly when the scorer matches the label" in {
    val labels =
      List("Save", "Save As", "Toggle Line Numbers", "Go to Line", "Open Recent File", "Split Pane Vertically")
    val terms = List("s", "sa", "line", "tln", "line toggle", "pane split", "zz", "open file", "go line", "vert")
    for
      label <- labels
      term  <- terms
    do
      withClue(s"$term in $label: ") {
        matched(term, label).nonEmpty shouldBe CommandRunnerSearch.fuzzyScore(term, label).isDefined
      }
  }

  it should "mark only indices inside the label, in order and without repeats" in {
    val shown = matched("pane split", "Split Pane Vertically")
    shown shouldBe shown.distinct.sorted
    all(shown) should (be >= 0 and be < "Split Pane Vertically".length)
  }
