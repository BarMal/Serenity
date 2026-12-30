package com.serenity.spellcheck

import scala.util.Random

import com.serenity.state.models.ProseRegion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A region-only scan from the top finds the region a line opens in without reading its words, so a check of the lines
  * on screen can start mid-document (#3225). It must agree with the tokenizer on every line.
  */
class ProseRegionScanSpec extends AnyFlatSpec with Matchers:

  private val pieces = Vector("the cat sat", "```", "~~~", "---", "...", "``` scala", "  ```", "plain text here", "")

  "The region after a line" should "be the one the tokenizer's step leaves, on every line of every text" in {
    val random = new Random(3225L)
    (1 to 200).foreach { _ =>
      val lines = Vector.fill(1 + random.nextInt(40))(pieces(random.nextInt(pieces.size)))
      lines.zipWithIndex.foldLeft(ProseRegion.Prose: ProseRegion) {
        case (region, (line, index)) =>
          val (stepped, _) = ProseTokenizer.step(region, line, index)
          withClue(s"line $index '$line' from $region: ")(
            ProseTokenizer.regionAfter(region, line, index) shouldBe stepped
          )
          stepped
      }
    }
  }
