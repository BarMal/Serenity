package com.serenity.ui.layout

import java.awt.Font

import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which text needs more than one glyph per character to be laid out is the JDK's answer, `Font.textRequiresLayout`,
  * and is now data (#2660, the last AWT font dependency, PR 6): a table of the nine ranges the JDK flags. This holds
  * the table to the JDK over every character of the Basic Multilingual Plane, over strings with surrogate pairs, and
  * over every slice the callers ask about, so the JDK stops being asked.
  */
class ComplexTextParitySpec extends AnyFlatSpec with Matchers:

  private def jdk(chars: Array[Char], from: Int, until: Int): Boolean = Font.textRequiresLayout(chars, from, until)

  "The complex text ranges" should "be the nine the JDK flags, 2,700 characters" in {
    ComplexText.Ranges shouldBe Vector(
      0x0300 -> 0x036f,
      0x0590 -> 0x06ff,
      0x0900 -> 0x0e7f,
      0x0f00 -> 0x109f,
      0x1100 -> 0x11fe,
      0x1780 -> 0x17ff,
      0x200c -> 0x200d,
      0x202a -> 0x202e,
      0x206a -> 0x206f
    )
    ComplexText.Ranges.map((low, high) => high - low + 1).sum shouldBe 2700
  }

  "Every character of the Basic Multilingual Plane" should "need layout as the JDK says" in {
    val wrong = (0 to 0xffff).filter { code =>
      val chars = Array(code.toChar)
      ComplexText.requiresLayout(chars, 0, 1) != jdk(chars, 0, 1)
    }
    wrong.map(code => f"U+$code%04X") shouldBe empty
  }

  "Strings" should "need layout as the JDK says, over every slice, with surrogate pairs and the edges of each range" in {
    val random = new Random(2660)
    val edges  = ComplexText.Ranges.flatMap((low, high) => List(low - 1, low, high, high + 1)).map(_.toChar)
    def pick(): Char = random.nextInt(5) match
      case 0 => edges(random.nextInt(edges.length))
      case 1 => (0x20 + random.nextInt(0x5f)).toChar
      case 2 => (0xd800 + random.nextInt(0x800)).toChar
      case _ => random.nextInt(0x10000).toChar
    val wrong = (0 until 30000).flatMap { _ =>
      val chars = Array.fill(random.nextInt(49))(pick())
      val from  = if chars.isEmpty then 0 else random.nextInt(chars.length + 1)
      val until = from + random.nextInt(chars.length - from + 1)
      Option.when(ComplexText.requiresLayout(chars, from, until) != jdk(chars, from, until))(
        s"${chars.map(char => f"${char.toInt}%04X").mkString(" ")} [$from, $until)"
      )
    }
    wrong shouldBe empty
  }

  it should "not need layout when the slice is empty" in {
    ComplexText.requiresLayout(Array('̀'), 0, 0) shouldBe false
    ComplexText.requiresLayout(Array.empty[Char], 0, 0) shouldBe false
  }
