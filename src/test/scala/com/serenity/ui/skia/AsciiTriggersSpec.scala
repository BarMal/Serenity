package com.serenity.ui.skia

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A font's triggers are the character sequences its shaping reads across three or more characters; a stretch with one
  * anywhere in it is shaped rather than read off the font's ASCII table, so the matcher must find every one.
  */
class AsciiTriggersSpec extends AnyFlatSpec with Matchers:

  private def pattern(sets: String*): Vector[AsciiCharSet] = sets.toVector.map(AsciiCharSet.of)

  private val abThenCThenDe = AsciiTriggers.of(Vector(pattern("ab", "c", "de")))

  "A trigger" should "match a stretch holding a character of each position's set, in order" in {
    Vector("acd", "ace", "bcd", "bce").map(abThenCThenDe.matchesIn) shouldBe Vector.fill(4)(true)
  }

  it should "match at the start of a stretch, at its end, and inside it" in {
    Vector("bcexx", "xxacd", "x bce x").map(abThenCThenDe.matchesIn) shouldBe Vector(true, true, true)
  }

  it should "not match when any position's character is outside its set" in {
    Vector("xcd", "axd", "acx", "a c d", "dca").map(abThenCThenDe.matchesIn) shouldBe Vector.fill(5)(false)
  }

  it should "not match a stretch shorter than itself, nor a match cut off by the stretch's end" in {
    Vector("", "a", "ac", "xxac").map(abThenCThenDe.matchesIn) shouldBe Vector.fill(4)(false)
  }

  it should "find a match that starts inside a failed one" in {
    AsciiTriggers.of(Vector(pattern("a", "a", "b"))).matchesIn("aaab") shouldBe true
  }

  it should "find every pattern that starts with the same character" in {
    val triggers = AsciiTriggers.of(Vector(pattern("a", "b", "c"), pattern("a", "b", "d"), pattern("ax", "y", "z")))
    Vector("abd", "abc", "xyz", "ayz", "abz").map(triggers.matchesIn) shouldBe Vector(true, true, true, true, false)
  }

  it should "never match across a character outside printable ASCII" in {
    val triggers = AsciiTriggers.of(Vector(pattern("a", "b", "c")))
    Vector("a\u00e9bc", "ab\tc", "a\u00e9c").map(triggers.matchesIn) shouldBe Vector(false, false, false)
  }

  it should "match tabs and spaces only where its sets hold them" in {
    AsciiTriggers.of(Vector(pattern(" ", "-", " "))).matchesIn("a - b") shouldBe true
  }

  "No triggers" should "match nothing" in {
    AsciiTriggers.none.matchesIn("anything at all ... ///") shouldBe false
    AsciiTriggers.none.patternCount shouldBe 0
  }

  "Triggers" should "count each distinct pattern once" in {
    AsciiTriggers
      .of(Vector(pattern("a", "b", "c"), pattern("a", "b", "c"), pattern("a", "b", "d")))
      .patternCount shouldBe 2
  }

  they should "say how often they would start at a position of uniformly random printable ASCII" in {
    val everything = AsciiCharSet.of((' ' to '~').mkString)
    AsciiTriggers.of(Vector(Vector(everything, everything, everything))).density shouldBe 1.0 +- 1e-9
    AsciiTriggers.of(Vector(pattern("ab", "c", "d"), pattern("e", "f", "g"))).density shouldBe
      (2.0 / 95 / 95 / 95 + 1.0 / 95 / 95 / 95) +- 1e-12
  }

  "A character set" should "hold exactly the printable ASCII it was made of" in {
    val set = AsciiCharSet.of(" ~a\u00e9")
    Vector(' ', '~', 'a', 'b', '\u00e9', '\t').map(set.contains) shouldBe Vector(true, true, true, false, false, false)
    set.size shouldBe 3
  }

  it should "find patterns that share a first character but not a second, each where its own second follows" in {
    val triggers = AsciiTriggers.of(Vector(Vector("a", "b", "c"), Vector("a", "x", "y")).map(_.map(AsciiCharSet.of)))
    List("abc", "axy", "zzaxy", "abaxy").map(triggers.matchesIn) shouldBe List(true, true, true, true)
    List("ab", "abx", "axc", "acb").map(triggers.matchesIn) shouldBe List(false, false, false, false)
  }

  it should "match a pattern whose second position is a set at each of its characters" in {
    val triggers = AsciiTriggers.of(List(Vector(AsciiCharSet.of("f"), AsciiCharSet.of("aeiou"), AsciiCharSet.of("t"))))
    List("fat", "fit", "fut", "a fet").map(triggers.matchesIn) shouldBe List(true, true, true, true)
    List("fxt", "ft", "fa").map(triggers.matchesIn) shouldBe List(false, false, false)
  }
