package com.serenity.perf

import java.nio.file.Path

import com.serenity.config.AppConfig
import com.serenity.config.AppConfigOps.withStartPageStyle
import com.serenity.config.StartPageStyle
import com.serenity.rope.Balance
import com.serenity.state.models.*

/** One frame of the start page, with a full list of recent files and folders, in each of its layouts. The whole page is
  * painted every frame, so this is also what a key that moves the selection costs.
  */
private[perf] object StartPageBenchmarks:

  given Balance = Balance.default

  def benchmarks: List[BenchmarkRunner.Benchmark] =
    StartPageStyle.values.toList.map { style =>
      lazy val frames = LaptopFrameBenchmarks.PersistingFrames()
      lazy val state  = showing(style)
      BenchmarkRunner.Benchmark(
        s"laptop.render.start_page.${style.configKey}.skia_raster",
        2,
        12,
        () => assert(LaptopFrameBenchmarks.hasPixels(frames.render(state, Damage.Everything)), s"$style drew nothing"),
        () => frames.render(state, Damage.Everything)
      )
    }

  private def showing(style: StartPageStyle): AppState =
    val home = Path.of("/home/reader")
    val page = StartupPageContent.createStartPage(
      sessionExists = true,
      recentFiles = (1 to 5).map(n => home.resolve(s"writing/harbour/draft/chapter-$n.md")).toList,
      recentFolders = (1 to 5).map(n => home.resolve(s"code/project-$n")).toList,
      home = Some(home)
    )
    val initial = AppState.initial(AppConfig.default.withStartPageStyle(style))
    val surface = UiSurface(
      SurfaceId("start-page"),
      SurfaceContent.StartPage(page),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    initial.copy(runtime =
      initial.runtime.copy(uiSurfaces = List(surface), viewportSize = Some(LaptopFrameBenchmarks.viewport))
    )
