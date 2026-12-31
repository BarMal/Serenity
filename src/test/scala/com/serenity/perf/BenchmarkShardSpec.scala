package com.serenity.perf

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** CI runs the base commit's suite and the head's, each cut into shards by its own list of rows, and compares a row
  * only where one job measured both. So a row's shard may depend on nothing but its name.
  */
class BenchmarkShardSpec extends AnyFlatSpec with Matchers:

  private lazy val suite: List[String] = PerformanceBenchmarks.names

  private def shardsOf(count: Int): List[BenchmarkShard] = (1 to count).toList.map(BenchmarkShard(_, count))

  private def judged(base: List[String], head: List[String], count: Int): List[String] =
    shardsOf(count).flatMap { shard =>
      val measuredOnBase = shard.select(base)(identity).toSet
      shard.select(head)(identity).filter(measuredOnBase)
    }

  "A shard" should "be read from index/count" in {
    BenchmarkShard.parse("2/3") shouldBe Right(BenchmarkShard(2, 3))
    BenchmarkShard.parse("1/1") shouldBe Right(BenchmarkShard(1, 1))
  }

  it should "reject an index outside 1..count and anything that is not index/count" in
    List("0/2", "3/2", "2/0", "x", "1/", "/2", "1/2/3", "-1/2").foreach(text =>
      withClue(text)(BenchmarkShard.parse(text).isLeft shouldBe true)
    )

  it should "keep the suite's order and, together with the others, take every row once" in
    List(2, 3, 4).foreach { count =>
      val selected = shardsOf(count).map(_.select(suite)(identity))
      withClue(s"$count shards: ") {
        selected.flatten should contain theSameElementsAs suite
        selected.foreach(rows => rows shouldBe suite.filter(rows.toSet))
      }
    }

  it should "leave every row both commits have in one job, wherever a commit adds rows" in
    List(2, 3).foreach { count =>
      val added = List("added.first", "added.second", "added.third")
      List(0, suite.size / 2, suite.size).foreach { at =>
        val head = suite.take(at) ::: added ::: suite.drop(at)
        withClue(s"$count shards, rows added at $at, not judged: ")(
          suite.diff(judged(suite, head, count)) shouldBe Nil
        )
      }
    }

  it should "leave every row both commits have in one job when a commit drops or reorders rows" in {
    val dropped = suite.drop(5)
    dropped.diff(judged(suite, dropped, 3)) shouldBe Nil
    suite.diff(judged(suite, suite.reverse, 3)) shouldBe Nil
  }

  it should "stay where it is from one commit to the next, as a new rule would leave most rows unjudged once" in {
    def shardOf(name: String, count: Int): List[Int] =
      shardsOf(count).filter(_.select(List(name))(identity).nonEmpty).map(_.index)
    val names = List(
      "rope.large_json.search",
      "rope.large_json.cursor_offset",
      "render.full_frame.skia_raster",
      "render.modal_wrap.long_confirm.cold_pixels",
      "reducer.normal_editing"
    )
    names.map(name => (shardOf(name, 3), shardOf(name, 2))) shouldBe List(
      (List(2), List(1)),
      (List(3), List(2)),
      (List(3), List(1)),
      (List(2), List(1)),
      (List(3), List(1))
    )
  }

  it should "hold a fair part of the suite, since the slowest shard sets a merge train's time" in {
    shardsOf(3).foreach(shard => shard.select(suite)(identity).size should be <= suite.size * 40 / 100)
    shardsOf(2).foreach(shard => shard.select(suite)(identity).size should be <= suite.size * 60 / 100)
  }

  it should "take everything when there is only one shard" in {
    BenchmarkShard(1, 1).select(suite)(identity) shouldBe suite
  }

  it should "take nothing from an empty suite" in {
    BenchmarkShard(2, 2).select(List.empty[String])(identity) shouldBe Nil
  }

  "The arguments" should "separate a --shard option from the benchmark names" in {
    BenchmarkShard.fromArgs(List("--shard=2/2", "layout.", "render.")) shouldBe Right(
      (Some(BenchmarkShard(2, 2)), List("layout.", "render."))
    )
    BenchmarkShard.fromArgs(List("layout.")) shouldBe Right((None, List("layout.")))
    BenchmarkShard.fromArgs(Nil) shouldBe Right((None, Nil))
  }

  they should "fail on a malformed --shard" in {
    BenchmarkShard.fromArgs(List("--shard=3/2")).isLeft shouldBe true
  }
