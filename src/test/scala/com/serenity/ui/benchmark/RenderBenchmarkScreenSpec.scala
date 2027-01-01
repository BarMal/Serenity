package com.serenity.ui.benchmark

import java.io.{ByteArrayOutputStream, PrintStream}

import cats.effect.ExitCode
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.testkit.TestMeasure
import com.serenity.ui.display.ScreenInfo
import com.serenity.ui.terminal.SwingBenchmarkWindows
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RenderBenchmarkScreenSpec extends AnyFlatSpec with Matchers:

  "RenderBenchmark.run" should "refuse to start, saying why, when there is no screen to open windows on" in {
    val captured = new ByteArrayOutputStream()

    val code = RenderBenchmark
      .run(
        RenderBenchmarkOptions(widthPx = 640, heightPx = 400, frames = 2, warmup = 1),
        TestTemp.directory("render-benchmark-no-screen"),
        new PrintStream(captured, true),
        TestMeasure.layoutMeasurerFor,
        screens = ScreenInfo.none,
        windowSystem = Right(SwingBenchmarkWindows)
      )
      .unsafeRunSync()

    code shouldBe ExitCode.Error
    captured.toString should include("needs a display")
  }
