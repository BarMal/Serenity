package com.serenity.ui.benchmark

import java.io.PrintStream
import java.nio.file.{Files, Path}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

import cats.effect.{ExitCode, IO}
import com.serenity.app.RenderBackendSelection.Probe
import com.serenity.ui.display.ScreenInfo
import com.serenity.ui.layout.TextMeasurer
import com.serenity.ui.renderer.BackendCaches
import com.serenity.ui.skia.{SkiaProbe, SkiaRasterSurfaceFactory}

/** `--render-benchmark`: runs the side-by-side timing, prints the report and keeps it as Markdown and JSON, without
  * starting the editor.
  */
object RenderBenchmark:

  private val Stamp = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss")

  /** `startup` is the launch's toolkit and renderer choice, which the report records. */
  def run(
    options: RenderBenchmarkOptions,
    outputDirectory: Path,
    out: PrintStream,
    measurerFor: BackendCaches => Option[TextMeasurer],
    startup: String = "",
    screens: ScreenInfo,
    windowSystem: Either[String, BenchmarkWindows]
  ): IO[ExitCode] =
    screens.defaultScreen.map(_.map(screen => windowSystem.map(screen -> _))).flatMap {
      case None =>
        IO(out.println("The render benchmark opens real windows and needs a display; none is available."))
          .as(ExitCode.Error)
      case Some(Left(reason)) =>
        IO(out.println(s"The render benchmark cannot open its windows: $reason")).as(ExitCode.Error)
      case Some(Right((screen, windows))) =>
        for
          probe <- SkiaProbe.run
          report <- RenderBenchmarkRunner.run(
            options,
            measurerFor,
            windows,
            skiaProbe = skiaProbe(probe),
            startup = startup,
            rasterFactory = Option.when(windows.rasterArm)(SkiaRasterSurfaceFactory),
            refresh = screen.refresh
          )
          _ <- IO.blocking(keep(report, outputDirectory, out))
        yield ExitCode.Success
    }

  private def skiaProbe(probe: Probe): Either[String, Unit] =
    probe match
      case Probe.Loaded           => Right(())
      case Probe.Failed(cause, _) => Left(cause)

  private def keep(report: BenchmarkReport, directory: Path, out: PrintStream): Unit =
    val stem = s"render-benchmark-${LocalDateTime.now().format(Stamp)}"
    val _    = Files.createDirectories(directory)
    val md   = Files.writeString(directory.resolve(s"$stem.md"), report.markdown)
    val json = Files.writeString(directory.resolve(s"$stem.json"), report.json)
    out.println(report.markdown)
    out.println(s"Saved: $md and $json")
