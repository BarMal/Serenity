package com.serenity.perf

import com.serenity.perf.SkiaGlPresentBenchmarks.{Passes, Presents}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Run in one order only, the first kind of present carried the JVM's warm-up in every launch and looked slower. */
class SkiaGlPresentPassesSpec extends AnyFlatSpec with Matchers:

  private val (warmUp, reported) = Passes.partition(_.number.isEmpty)

  "The present benchmark" should "run every kind of present once unreported before it reports any" in {
    Passes.take(warmUp.size) shouldBe warmUp
    warmUp.map(_.presents) should contain theSameElementsAs Presents.values
  }

  it should "report each kind as often first as last" in {
    val passes = reported.groupBy(_.number).values.map(_.map(_.presents)).toList
    passes.foreach(_ should contain theSameElementsAs Presents.values)
    Presents.values.foreach(kind =>
      passes.count(_.headOption.contains(kind)) shouldBe passes.count(_.lastOption.contains(kind))
    )
  }
