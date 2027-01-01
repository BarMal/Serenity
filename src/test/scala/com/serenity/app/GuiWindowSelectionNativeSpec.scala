package com.serenity.app

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.config.{AppConfig, PreferredWindowSize}
import com.serenity.diagnostics.FrameTimings
import com.serenity.testkit.SdlNativeTest
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.sdl.{Sdl, SdlWindowHost}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The SDL window opened the way `--window-host=sdl3` opens it. Run with `sbt sdlNativeTest`. */
@DoNotDiscover
class GuiWindowSelectionNativeSpec extends AnyFlatSpec with Matchers:

  // Read apart from `assume`, which would print the whole environment into the log of a run without one.
  private val onWayland = sys.env.contains("WAYLAND_DISPLAY")

  private val cells = CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)

  private def opened(config: AppConfig): PreferredWindowSize =
    val opening = GuiWindowSelection.Opening(
      cells,
      cells,
      config,
      _ => FrameTimings(),
      "selection spec",
      _ => IO.unit,
      _ => (),
      () => fail("the SDL window asked for the Swing window's surfaces")
    )
    GuiWindowSelection
      .open(
        WindowHostRequest(WindowHostChoice.Sdl3, named = true),
        opening,
        () => Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_))
      )
      .use { opened =>
        val window = opened.window
        opened.notice shouldBe None
        window.host shouldBe a[SdlWindowHost]
        window.painter shouldBe a[SdlFramePainter]
        IO(window.host.control.currentPreferredWindowSize)
      }
      .timeout(30.seconds)
      .unsafeRunSync()

  "The chosen SDL window" should "open at the size the config asks for, or the usual one" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    val size = PreferredWindowSize(900, 500)
    opened(AppConfig.conventional.withPreferredWindowSize(size)) shouldBe size
    opened(AppConfig.conventional) shouldBe PreferredWindowSize.Default
  }
