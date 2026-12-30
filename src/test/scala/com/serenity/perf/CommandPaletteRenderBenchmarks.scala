package com.serenity.perf

import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ListRows}
import com.serenity.state.models.{SurfaceContent, SurfaceId}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{CommandRunnerSurfaceComposition, LayoutRect, SurfaceFrameLayout}
import com.serenity.ui.renderer.{MeasuredTextAdvances, TextOverlayRenderer, TextOverlayView}
import com.serenity.ui.theme.Theme
import com.serenity.{FramePixels, ReferenceFrames}

/** The open command palette painted on a surface that measures text, which is where two-line rows add work: each row
  * fits and draws its description on a line of its own. The one-line row is the same palette painted the old shape.
  */
private[perf] object CommandPaletteRenderBenchmarks:

  private val widthPx  = 720
  private val heightPx = 480
  private val font     = TestFontSpecs.logical("SansSerif", 14f)
  private val cells    = TestMeasure.cellMetrics(font)
  private val rect     = LayoutRect(0, 0, widthPx / cells.charWidth, heightPx / cells.lineHeight)
  private val advances = MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())

  private def repaint(rows: ListRows): () => FramePixels =
    val config  = AppConfig.conventional.withListRows(rows)
    val runner  = CommandRunner.empty.activate(CommandRegistry.default, config)
    val content = SurfaceContent.CommandPalette(runner)
    val painted = ReferenceFrames.over(widthPx, heightPx, cells, font, widthPx, heightPx)
    val overlay = TextOverlayView(
      rect = rect,
      composition = Some(
        CommandRunnerSurfaceComposition.forRunner(
          runner,
          rect,
          config.effectiveCommandRunnerItemGapRows,
          SurfaceFrameLayout.itemTargetRowsFor(content, config),
          showKeyHints = config.surfaceConfig.commandRunnerShowKeyHints
        )
      ),
      surfaceId = Some(SurfaceId("command-runner"))
    )
    () =>
      TextOverlayRenderer.render(painted.surface, overlay, Theme.light, config, false, font, cells, advances)
      painted.frame

  private def inkedRows(frame: FramePixels): Int =
    val pixels = frame.rgbPixels
    (0 until frame.heightPx).count { y =>
      val row = y * frame.widthPx
      (0 until frame.widthPx).exists(x => pixels(row + x) != pixels(row))
    }

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    List(ListRows.TwoLine -> "two_line", ListRows.OneLine -> "one_line").map { (rows, label) =>
      val painted = repaint(rows)
      BenchmarkRunner.Benchmark(
        s"command_runner.palette.render_$label",
        3,
        12,
        () => assert(inkedRows(painted()) > heightPx / 4, s"the $label palette drew too little"),
        () => painted()
      )
    }

end CommandPaletteRenderBenchmarks
