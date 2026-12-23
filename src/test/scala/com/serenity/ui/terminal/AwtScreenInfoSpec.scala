package com.serenity.ui.terminal

import java.awt.{GraphicsEnvironment, Toolkit}

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.HeadlessAwtTest
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.display.{RefreshRate, Screen}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The only place that reads AWT's default screen device. */
class AwtScreenInfoSpec extends AnyFlatSpec with Matchers:

  "AwtScreenInfo" should "report AWT's default screen device: its bounds, usable area, scale and refresh" in {
    assume(!GraphicsEnvironment.isHeadless, "a screen to report needs a display")
    val device   = GraphicsEnvironment.getLocalGraphicsEnvironment.getDefaultScreenDevice
    val config   = device.getDefaultConfiguration
    val bounds   = config.getBounds
    val insets   = Toolkit.getDefaultToolkit.getScreenInsets(config)
    val scale    = config.getDefaultTransform
    val expected = Screen(
      width = bounds.width,
      height = bounds.height,
      usableWidth = bounds.width - insets.left - insets.right,
      usableHeight = bounds.height - insets.top - insets.bottom,
      scale = DeviceScale(scale.getScaleX.max(1.0), scale.getScaleY.max(1.0)),
      refresh = RefreshRate.of(device.getDisplayMode.getRefreshRate)
    )

    AwtScreenInfo.defaultScreen.unsafeRunSync() shouldBe Some(expected)
  }

  it should "never report a scale below 1, or a refresh rate that is not positive" in {
    AwtScreenInfo.defaultScreen.unsafeRunSync().foreach { screen =>
      screen.scale.x should be >= 1.0
      screen.scale.y should be >= 1.0
      screen.refresh.hz should be > 0.0
    }
  }

  it should "report no screen on a headless JVM" taggedAs HeadlessAwtTest in {
    withClue("run it with `sbt headlessAwtTest` on a JVM started with -Djava.awt.headless=true: ")(
      GraphicsEnvironment.isHeadless shouldBe true
    )

    AwtScreenInfo.defaultScreen.unsafeRunSync() shouldBe None
  }
