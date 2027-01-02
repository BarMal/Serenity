package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EditorMenuBenchmarksSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  "The editor menu benchmarks" should "time opening the menu, and the frames it is drawn in beside one it is not" in {
    EditorMenuBenchmarks.benchmarks.map(_.name) shouldBe List(
      "state.editor_menu.open_short",
      "state.editor_menu.open_full",
      "laptop.render.editor_menu.closed_frame_2x.skia_raster",
      "laptop.render.editor_menu.closed_redraw_2x.skia_raster",
      "laptop.render.editor_menu.open_close_short_2x.skia_raster",
      "laptop.render.editor_menu.open_close_full_2x.skia_raster",
      "laptop.render.editor_menu.highlight_short_2x.skia_raster",
      "laptop.render.palette.open_close_2x.skia_raster",
      "laptop.render.find.open_close_2x.skia_raster",
      "laptop.render.palette.letter_2x.skia_raster",
      "laptop.render.find.letter_2x.skia_raster"
    )
  }

  they should "each do what they time" in EditorMenuBenchmarks.benchmarks.foreach(_.verify())
