package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import cats.effect.unsafe.implicits.global
import com.serenity.diagnostics.FrameCounts
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, SdlNativeTest}
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.ui.skia.{GlFrameSettings, SkiaGlContext, SkiaGlFrames, SkiaGlTargets, SkiaGlWindowFixture}
import org.jetbrains.skia.{Bitmap, ImageInfo, Surface}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The frame-count ratchet's window scenarios, drawn straight onto a GL window's surface as the SDL3 host draws them
  * (#2575 C3). What a frame plans, draws and presents does not depend on the surface, so every count must equal the CPU
  * raster baseline in `frame-counts.tsv`: a GL frame that redraws rows the raster one keeps fails here. And a frame
  * built on the one before it must leave the surface exactly as the same state drawn from scratch would, which catches
  * a GPU surface that drops a move the planner relied on (#2893) or paints into rows the frame keeps (#2908).
  *
  * On SDL's `offscreen` driver (Mesa's software GL), through `sbt sdlNativeTest`.
  */
@DoNotDiscover
class GlFrameCountNativeSpec extends AnyFlatSpec with Matchers with SkiaGlWindowFixture with ReleasesStateManagers:

  private val scale    = FrameCountBaseline.DeviceScale
  private val widthPx  = math.ceil(FrameCountScenarios.LogicalWidthPx * scale).toInt
  private val heightPx = math.ceil(FrameCountScenarios.LogicalHeightPx * scale).toInt

  /** The renderer's frames on one persisting offscreen surface of a GL window. */
  final private class GlSurface(context: SkiaGlContext):
    private val targets = SkiaGlTargets(context)
    private val frames  = SkiaGlFrames(context, targets)
    private val caches  = FrameCountScenarios.pinnedInterCaches()
    private val screen  = ScreenIdentity(this)
    caches.frameCounters.setEnabled(true)

    private val settings = GlFrameSettings(
      FrameCountScenarios.cellMetrics,
      FrameCountScenarios.codeFontSpec,
      FrameCountScenarios.LogicalWidthPx,
      FrameCountScenarios.LogicalHeightPx,
      scale,
      caches.surfaceText,
      caches.backendCaches,
      screen
    )

    def draw(state: AppState, damage: Damage): FrameCounts =
      frames
        .draw(settings)(FrameCountScenarios.planFrame(state, damage, _, caches, screen))
        .fold(reason => fail(s"no GL frame: $reason"), identity)
      caches.frameCounters.lastFrame

    def pixels: Array[Byte] =
      targets.ensure(widthPx, heightPx, scale).fold(reason => fail(reason), made => pixelBytes(made.offscreen))

    def close(): Unit = targets.close()

  /** A GL window's frame loop, which after every frame compares its surface with the same state drawn from scratch on a
    * second one, and adds to `differences` how the two differ.
    */
  final private class GlFrames(context: SkiaGlContext, loop: Int, differences: AtomicReference[Vector[String]])
      extends FrameCountScenarios.SurfaceFrames:
    private val kept        = GlSurface(context)
    private val fromScratch = GlSurface(context)
    private val drawn       = new AtomicReference(0)

    def render(state: AppState, damage: Damage): FrameCounts =
      val counts = kept.draw(state, damage)
      val _      = fromScratch.draw(state, Damage.Everything)
      val frame  = drawn.updateAndGet(_ + 1)
      difference(kept.pixels, fromScratch.pixels).foreach { found =>
        differences.updateAndGet(_ :+ s"loop $loop, frame $frame: $found")
      }
      counts

    def close(): Unit =
      kept.close()
      fromScratch.close()

  private def pixelBytes(surface: Surface): Array[Byte] =
    val info   = ImageInfo.Companion.makeN32Premul(surface.getWidth, surface.getHeight)
    val bitmap = Bitmap()
    try
      require(bitmap.allocPixels(info) && surface.readPixels(bitmap, 0, 0), "cannot read the GL surface")
      bitmap.readPixels(info, surface.getWidth * 4, 0, 0)
    finally bitmap.close()

  /** How many device pixels differ and where the first one is; `None` when the two are the same. */
  private def difference(kept: Array[Byte], fromScratch: Array[Byte]): Option[String] =
    val differing =
      if java.util.Arrays.equals(kept, fromScratch) then Vector.empty
      else (0 until widthPx * heightPx).filter(i => (0 until 4).exists(b => kept(i * 4 + b) != fromScratch(i * 4 + b)))
    differing.headOption.map { first =>
      s"${differing.size} pixels differ from the state drawn from scratch, " +
        s"the first at (${first % widthPx}, ${first / widthPx})"
    }

  /** Every count of the window scenarios on GL, and every frame that differed from its state drawn from scratch. */
  private lazy val measured: (Vector[(String, Long)], Vector[String]) =
    onWindow(_.onSdlThread { owner =>
      SkiaGlContext.open(owner) match
        case Right(context) =>
          val opened      = new AtomicReference(Vector.empty[GlFrames])
          val differences = new AtomicReference(Vector.empty[String])
          try
            val counted = FrameCountScenarios.surfaceScenarios { () =>
              val frames = GlFrames(context, opened.get().size + 1, differences)
              val _      = opened.updateAndGet(_ :+ frames)
              frames
            }
            (counted.flatMap(_.entries), differences.get())
          finally
            opened.get().foreach(_.close())
            context.close()
        case Left(error) => fail(s"no Skia GL context: ${error.describe}")
    })

  "The window scenarios on the GL surface" should "count what the CPU raster baseline counts" taggedAs SdlNativeTest in {
    val (counts, _) = measured
    val scenarios   = counts.map(_._1).toSet
    val baseline    = FrameCountBaseline.load().fold(fail(_), identity).filter((key, _) => scenarios.contains(key))

    scenarios should not be empty
    FrameCountBaseline.changes(baseline, counts) shouldBe empty
  }

  it should "leave the surface as the same state drawn from scratch would, after every frame" taggedAs SdlNativeTest in {
    val (_, differences) = measured

    differences shouldBe empty
  }
