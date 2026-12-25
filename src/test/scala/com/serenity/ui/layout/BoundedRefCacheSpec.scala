package com.serenity.ui.layout

import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BoundedRefCacheSpec extends AnyFlatSpec with Matchers:

  private val comparisons = new AtomicLong(0L)
  private val hashes      = new AtomicLong(0L)

  /** A key whose equality costs, as an AWT font's does, with a hash of its own so only a real match is compared. */
  final private class Key(val id: Int):

    override def hashCode: Int =
      val _ = hashes.incrementAndGet()
      id

    override def equals(other: Any): Boolean =
      val _ = comparisons.incrementAndGet()
      other match
        case that: Key => that.id == id
        case _         => false

  private val valueComparisons = new AtomicLong(0L)

  /** A value whose equality walks it, as a whole layout's does. */
  final private class Drawn(val id: Int):

    override def hashCode: Int = id

    override def equals(other: Any): Boolean =
      val _ = valueComparisons.incrementAndGet()
      other match
        case that: Drawn => that.id == id
        case _           => false

  private def cache(capacity: Int) = new BoundedRefCache[Key, Int](new AtomicInteger(capacity))

  "A bounded cache" should "keep the most recently written entries and drop the oldest" in {
    val held = cache(3)
    (1 to 5).foreach(id => held.put(Key(id), id))

    held.snapshot.keySet.map(_.id) shouldBe Set(3, 4, 5)
    held.get(Key(1)) shouldBe None
    held.get(Key(5)) shouldBe Some(5)
  }

  it should "count writing an entry again as the newest write" in {
    val held = cache(3)
    (1 to 3).foreach(id => held.put(Key(id), id))
    held.put(Key(1), 10)
    held.put(Key(4), 4)

    held.snapshot.keySet.map(_.id) shouldBe Set(1, 3, 4)
    held.get(Key(1)) shouldBe Some(10)
  }

  it should "forget a removed entry, and keep the order of the others" in {
    val held = cache(3)
    (1 to 3).foreach(id => held.put(Key(id), id))
    held.remove(Key(2))
    held.put(Key(4), 4)
    held.put(Key(5), 5)

    held.snapshot.keySet.map(_.id) shouldBe Set(3, 4, 5)
  }

  it should "keep the order of the entries it rewrites in bulk, and give new ones the newest places" in {
    val held = cache(3)
    (1 to 3).foreach(id => held.put(Key(id), id))
    held.replaceAll(entries => entries.map((key, value) => key -> (value * 10)) + (Key(4) -> 4))

    held.snapshot.keySet.map(_.id) shouldBe Set(2, 3, 4)
    held.get(Key(2)) shouldBe Some(20)
  }

  it should "compare a key with only a few others on a write, however many it holds" in {
    val capacity = 512
    val held     = cache(capacity)
    (0 until capacity).foreach(id => held.put(Key(id), id))
    comparisons.set(0L)

    (capacity until capacity * 2).foreach(id => held.put(Key(id), id))

    comparisons.get should be < (capacity * 4).toLong
  }

  // Rewriting a key used to leave a VectorMap tombstone behind, so a cache that never filled up grew by one slot per
  // write for as long as the renderer drew frames.
  it should "hold no more recency bookkeeping than entries, however often they are rewritten" in {
    val held = cache(16)
    (0 until 10).foreach(id => held.put(Key(id), id))
    (0 until 100_000).foreach(round => held.put(Key(round % 9), round))

    held.recencySize shouldBe held.snapshot.size
    held.snapshot.size shouldBe 10
  }

  it should "hold no more recency bookkeeping than entries after removals and bulk rewrites" in {
    val held = cache(16)
    (0 until 1_000).foreach { round =>
      held.put(Key(round % 12), round)
      held.remove(Key((round + 5) % 12))
      held.replaceAll(entries => entries - Key((round + 7) % 12) + (Key(round % 5) -> round))
    }

    held.recencySize shouldBe held.snapshot.size
  }

  // The frame-state caches are rewritten in bulk several times a frame, each changing an entry or two; rebuilding the
  // ordered view and every index on each one cost the e-reader typing frame ~0.04 ms of its ~3.4 (#2976).
  it should "touch each key about once when a bulk rewrite changes a single entry" in {
    val capacity = 512
    val held     = cache(capacity)
    (0 until capacity).foreach(id => held.put(Key(id), id))
    val _ = held.snapshot
    comparisons.set(0L)
    hashes.set(0L)

    held.modify(entries => (entries.updated(Key(7), -1), ()))

    (comparisons.get + hashes.get) should be < (capacity * 3).toLong
    held.get(Key(7)) shouldBe Some(-1)
    held.snapshot.keys.map(_.id).toList shouldBe (0 until capacity).toList
  }

  // The frame caches hold whole layouts; comparing a rebuilt layout with its old one walks both (#2976 follow-up).
  it should "not compare the values a bulk rewrite hands back" in {
    valueComparisons.set(0L)
    val held = new BoundedRefCache[Key, Drawn](new AtomicInteger(8))
    (0 until 8).foreach(id => held.put(Key(id), Drawn(id)))

    held.modify(entries => (entries.map((key, drawn) => key -> Drawn(drawn.id)), ()))

    valueComparisons.get shouldBe 0L
    held.snapshot.values.map(_.id).toList shouldBe (0 until 8).toList
  }

  it should "hand back the same ordered view until it is written again" in {
    val held = cache(8)
    List(3, 1, 4).foreach(id => held.put(Key(id), id))
    val first = held.snapshot
    held.snapshot should be theSameInstanceAs first
    held.put(Key(5), 5)
    held.snapshot should not be theSameInstanceAs(first)
  }

  it should "keep its entries and their order when a bulk rewrite changes nothing" in {
    val held = cache(8)
    List(3, 1, 4).foreach(id => held.put(Key(id), id))
    val before = held.snapshot
    held.replaceAll(identity)
    held.snapshot should be theSameInstanceAs before
  }

  it should "hand whole-map readers its entries oldest write first" in {
    val held = cache(8)
    List(3, 1, 4, 5, 2).foreach(id => held.put(Key(id), id))
    held.put(Key(1), 10)

    held.snapshot.keys.map(_.id).toList shouldBe List(3, 4, 5, 2, 1)
    held.modify(entries => (entries, entries.keys.map(_.id).toList)) shouldBe List(3, 4, 5, 2, 1)
  }

  it should "stay bounded when entries are removed after a bulk rewrite" in {
    val held = cache(16)
    (0 until 10).foreach(id => held.put(Key(id), id))
    held.replaceAll(identity)
    (0 until 10_000).foreach { round =>
      held.remove(Key(round % 9))
      held.put(Key(round % 9), round)
    }

    held.recencySize shouldBe held.snapshot.size
  }
