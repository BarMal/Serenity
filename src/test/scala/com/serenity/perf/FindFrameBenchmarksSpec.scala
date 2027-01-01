package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FindFrameBenchmarksSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  "The Find benchmarks" should "time the frames it is opened, typed in and left alone in" in {
    FindFrameBenchmarks.benchmarks.map(_.name) shouldBe List(
      "laptop.render.find.idle_frame_2x.skia_raster",
      "laptop.render.find.open_close_2x.skia_raster",
      "laptop.render.find.typed_letter_2x.skia_raster"
    )
  }

  they should "each do what they time" in FindFrameBenchmarks.benchmarks.foreach(_.verify())
