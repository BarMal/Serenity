package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import cats.effect.unsafe.implicits.global
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The novel rows of the GL frame benchmarks (#2489): the manuscript's typing, scroll and Page Down frames on GL, each
  * also timed until the GPU has finished, beside the CPU raster's typing and Page Down.
  */
class SkiaGlNovelRowsSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val metrics = TestMeasure.cellMetrics(LaptopFrameBenchmarks.codeFont)

  private val grid = ViewportSize(
    LaptopFrameBenchmarks.LogicalWidthPx / metrics.charWidth,
    LaptopFrameBenchmarks.LogicalHeightPx / metrics.lineHeight
  )

  final private class CountingFrames extends SkiaGlFrameBenchmarks.Frames:
    val renders = new AtomicInteger(0)
    def render(state: AppState, damage: Damage): Unit =
      val _ = renders.incrementAndGet()

  private lazy val novel = SkiaGlFrameBenchmarks.novelFrames(grid)

  private def caretLine(state: AppState): Option[Int] = state.activeCursorPosition.map(_.line)

  "The novel frames" should "hold the manuscript as Markdown, with its misspellings marked" in {
    novel.typed.persisted.buffers.values.exists(buffer =>
      buffer.document.language.contains(LanguageId.Markdown) && buffer.document.content.lineCount > 1_000
    ) shouldBe true
    novel.typed.runtime.languageService.diagnosticsState.diagnostics.values.exists(_.nonEmpty) shouldBe true
  }

  they should "scroll without repainting everything, and page the caret further down the book" in {
    DamageProducer.forTransition(novel.typed, novel.scrolled) should not be Damage.Everything
    caretLine(novel.paged).zip(caretLine(novel.scrolled)).exists(_ > _) shouldBe true
  }

  "The novel rows" should "be named by arm and frame, each GL frame also timed until the GPU has finished" in {
    SkiaGlFrameBenchmarks
      .novelBenchmarks(CountingFrames(), CountingFrames(), () => (), novel)
      .map(_.name) shouldBe List(
      "skia_gl.novel.cpu_raster.typing_frame_2x",
      "skia_gl.novel.cpu_raster.page_down_frame_2x",
      "skia_gl.novel.cpu_raster.palette_key_2x",
      "skia_gl.novel.gl.typing_frame_2x",
      "skia_gl.novel.gl.typing_frame_2x.gpu_finished",
      "skia_gl.novel.gl.scroll_frame_2x",
      "skia_gl.novel.gl.scroll_frame_2x.gpu_finished",
      "skia_gl.novel.gl.page_down_frame_2x",
      "skia_gl.novel.gl.page_down_frame_2x.gpu_finished",
      "skia_gl.novel.gl.palette_key_2x",
      "skia_gl.novel.gl.palette_key_2x.gpu_finished"
    )
  }

  they should "wait for the GPU once a frame in the gpu_finished rows and never in the others" in {
    val finishes = new AtomicInteger(0)
    val rows =
      SkiaGlFrameBenchmarks.novelBenchmarks(CountingFrames(), CountingFrames(), () => finishes.incrementAndGet(), novel)
    rows.foreach { row =>
      row.prepare()
      row.verify()
      val before = finishes.get
      val _      = row.run()
      val _      = row.run()
      (finishes.get - before) shouldBe (if row.name.endsWith(".gpu_finished") then 2 else 0)
    }
  }

  they should "draw each frame on its own arm, starting from a full repaint of the frame it steps from" in {
    val cpu  = CountingFrames()
    val gl   = CountingFrames()
    val rows = SkiaGlFrameBenchmarks.novelBenchmarks(cpu, gl, () => (), novel)
    rows.foreach { row =>
      val (mine, other) = if row.name.contains(".gl.") then (gl, cpu) else (cpu, gl)
      val (m0, o0)      = (mine.renders.get, other.renders.get)
      row.prepare()
      val _ = row.run()
      (mine.renders.get - m0) shouldBe 2
      other.renders.get shouldBe o0
    }
  }
