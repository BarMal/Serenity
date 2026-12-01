package com.serenity.ui.renderer

import com.serenity.ui.layout.WrappedLineCache
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GraphemeSegmentationCacheSpec extends AnyFlatSpec with Matchers:

  private def textOf(index: Int, length: Int): String =
    val head = s"$index:"
    head + "a" * (length - head.length)

  "The grapheme segmentation cache" should "retain at most as many characters as the wrapped-line cache however long the rows are" in {
    val cache = GraphemeSegmentationCache()
    (0 until 10).foreach { index =>
      val _ = cache.spansFor(textOf(index, 100_000))
      cache.retainedChars should be <= WrappedLineCache.DefaultMaxChars
    }
    cache.entryCount should be < 10
  }

  it should "compute but not retain a text longer than the cap" in {
    val cache = GraphemeSegmentationCache()
    val huge  = textOf(0, (WrappedLineCache.DefaultMaxChars + 1).toInt)
    cache.spansFor(huge).length shouldBe huge.length
    cache.entryCount shouldBe 0
    cache.retainedChars shouldBe 0L
  }

  it should "keep a text of exactly the cap" in {
    val cache = GraphemeSegmentationCache()
    val exact = textOf(0, WrappedLineCache.DefaultMaxChars.toInt)
    val first = cache.spansFor(exact)
    cache.spansFor(exact) should be theSameInstanceAs first
    cache.retainedChars shouldBe WrappedLineCache.DefaultMaxChars
  }

  it should "evict the least recently used texts first when characters run over" in {
    val cache = GraphemeSegmentationCache()
    val a     = textOf(0, 100_000)
    val b     = textOf(1, 100_000)
    val c     = textOf(2, 100_000)
    val first = cache.spansFor(a)
    val _     = cache.spansFor(b)
    val _     = cache.spansFor(a)
    val _     = cache.spansFor(c)
    cache.spansFor(a) should be theSameInstanceAs first
    cache.entryCount shouldBe 2
  }

  it should "still hold at most 4096 entries, evicting the oldest first" in {
    val cache = GraphemeSegmentationCache()
    val first = cache.spansFor("line 0")
    (1 to 4100).foreach(index => cache.spansFor(s"line $index"))
    cache.entryCount shouldBe 4096
    cache.spansFor("line 0") should not be theSameInstanceAs(first)
    val recent = cache.spansFor("line 4100")
    cache.spansFor("line 4100") should be theSameInstanceAs recent
  }
