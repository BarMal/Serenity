package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import cats.effect.unsafe.implicits.global
import com.serenity.diagnostics.FrameCounts
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.SdlNativeTest
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.ui.skia.{GlFrameSettings, SkiaGlContext, SkiaGlFrames, SkiaGlTargets, SkiaGlWindowFixture}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The frame-count ratchet's window scenarios, drawn straight onto a GL window's surface as the SDL3 host draws them
  * (#2575 C3). What a frame plans, draws and presents does not depend on the surface, so every count must equal the CPU
  * raster baseline in `frame-counts.tsv`: a GL frame that redraws rows the raster one keeps fails here.
  *
  * On SDL's `offscreen` driver (Mesa's software GL), through `sbt sdlNativeTest`.
  */
@DoNotDiscover
class GlFrameCountNativeSpec extends AnyFlatSpec with Matchers with SkiaGlWindowFixture:

  private val scale = FrameCountBaseline.DeviceScale

  /** A GL window's frame loop over one persisting offscreen surface. */
  final private class GlFrames(context: SkiaGlContext) extends FrameCountScenarios.SurfaceFrames:
    private val targets = SkiaGlTargets(context)
    private val frames  = SkiaGlFrames(context, targets)
    private val caches  = FrameCountScenarios.pinnedInterCaches()
    private val screen  = ScreenIdentity(this)
    caches.frameCounters.setEnabled(true)

    private def settings(forCaches: RenderCaches) =
      GlFrameSettings(
        FrameCountScenarios.cellMetrics,
        FrameCountScenarios.codeFontSpec,
        FrameCountScenarios.LogicalWidthPx,
        FrameCountScenarios.LogicalHeightPx,
        scale,
        forCaches.surfaceText,
        forCaches.backendCaches,
        screen
      )

    def render(state: AppState, damage: Damage): FrameCounts =
      frames
        .draw(settings(caches))(FrameCountScenarios.planFrame(state, damage, _, caches, screen))
        .fold(reason => fail(s"no GL frame: $reason"), identity)
      caches.frameCounters.lastFrame

    def close(): Unit = targets.close()

  private lazy val measured: Vector[(String, Long)] =
    onWindow(_.onSdlThread { owner =>
      SkiaGlContext.open(owner) match
        case Right(context) =>
          val opened = new AtomicReference(Vector.empty[GlFrames])
          try
            FrameCountScenarios
              .surfaceScenarios { () =>
                val frames = GlFrames(context)
                val _      = opened.updateAndGet(_ :+ frames)
                frames
              }
              .flatMap(_.entries)
          finally
            opened.get().foreach(_.close())
            context.close()
        case Left(error) => fail(s"no Skia GL context: ${error.describe}")
    })

  "The window scenarios on the GL surface" should "count what the CPU raster baseline counts" taggedAs SdlNativeTest in {
    val scenarios = measured.map(_._1).toSet
    val baseline  = FrameCountBaseline.load().fold(fail(_), identity).filter((key, _) => scenarios.contains(key))

    scenarios should not be empty
    FrameCountBaseline.changes(baseline, measured) shouldBe empty
  }
