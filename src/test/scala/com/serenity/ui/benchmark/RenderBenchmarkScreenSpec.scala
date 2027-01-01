package com.serenity.ui.benchmark

import java.io.{ByteArrayOutputStream, PrintStream}

import cats.effect.unsafe.implicits.global
import cats.effect.{ExitCode, IO, Resource}
import com.serenity.TestTemp
import com.serenity.testkit.TestMeasure
import com.serenity.ui.display.ScreenInfo
import com.serenity.ui.renderer.FrameSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RenderBenchmarkScreenSpec extends AnyFlatSpec with Matchers:

  /** A window system whose screen is missing; opening a window in it fails the spec. */
  private object Screenless extends BenchmarkWindows:
    def windowSystem: String = "screenless"
    def screens: ScreenInfo  = ScreenInfo.none
    def open(name: String, factory: FrameSurfaceFactory, size: WindowPx, fonts: BenchmarkFonts) =
      Resource.eval(IO.raiseError(new AssertionError("opened a window without a screen")))

  "RenderBenchmark.run" should "refuse to start, saying why, when there is no screen to open windows on" in {
    val captured = new ByteArrayOutputStream()

    val code = RenderBenchmark
      .run(
        RenderBenchmarkOptions(widthPx = 640, heightPx = 400, frames = 2, warmup = 1),
        TestTemp.directory("render-benchmark-no-screen"),
        new PrintStream(captured, true),
        TestMeasure.layoutMeasurerFor,
        windowSystem = Right(Screenless)
      )
      .unsafeRunSync()

    code shouldBe ExitCode.Error
    captured.toString should include("needs a display")
  }

  it should "say why the window system cannot open its windows before asking it for a screen" in {
    val captured = new ByteArrayOutputStream()

    val code = RenderBenchmark
      .run(
        RenderBenchmarkOptions(widthPx = 640, heightPx = 400, frames = 2, warmup = 1),
        TestTemp.directory("render-benchmark-no-windows"),
        new PrintStream(captured, true),
        TestMeasure.layoutMeasurerFor,
        windowSystem = Left("libSDL3 did not load")
      )
      .unsafeRunSync()

    code shouldBe ExitCode.Error
    captured.toString should include("cannot open its windows: libSDL3 did not load")
  }
