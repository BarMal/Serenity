package com.serenity.rope

import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** A whole-document row count reads every line in order, and walking the rope from its root for each one cost it about
  * 6% (#2445). A reader that carries on from the last line it read must hand out exactly what `getLine` does, in
  * whatever order it is asked.
  */
class LineReaderSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  given Balance = Balance(weightBalance = 1000, heightBalance = 5, leafChunkSize = 16)

  private val lineText: Gen[String] =
    Gen.oneOf(
      Gen.const(""),
      Gen.alphaStr.map(_.take(40)),
      Gen.listOf(Gen.oneOf("ab", "é", "日本", "\t", "😀", " ")).map(_.mkString)
    )

  private val document: Gen[String] = Gen.listOf(lineText).map(_.mkString("\n"))

  private def reads(lineCount: Int): Gen[List[Int]] =
    Gen.listOf(
      Gen.frequency(
        8 -> Gen.const(-1),
        1 -> Gen.choose(-2, lineCount + 2)
      )
    )

  "A line reader" should "hand out what getLine does, read in order, skipping about or past the end" in
    forAll(document.flatMap(text => reads(text.count(_ == '\n') + 1).map(text -> _))) { (text, steps) =>
      val rope   = Rope(text)
      val reader = LineReader(rope)
      steps.foldLeft(0) { (next, step) =>
        val line = if step == -1 then next else step
        reader.line(line) shouldBe rope.getLine(line)
        line + 1
      }
    }

  it should "read a document of many chunks through, line by line" in {
    val text   = (0 until 3000).map(index => s"line $index " + "x" * (index % 97)).mkString("\n")
    val rope   = Rope(text)
    val reader = LineReader(rope)
    (0 until rope.lineCount).foreach(line => reader.line(line) shouldBe rope.getLine(line))
  }
