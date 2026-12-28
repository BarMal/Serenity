package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.diagnostics.FrameCounts
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, SdlNativeTest}
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.ui.skia.{GlFrameSettings, ShownFrames}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The frame-count ratchet's window scenarios (typing, scrolling, paging and the rest) shown with presents that copy
  * only what the window's buffer lacks: every swap has to show what copying the whole frame would (#2489). A place the
  * renderer paints without saying so would be left stale on the window, and fails here.
  */
@DoNotDiscover
class GlPartialPresentNativeSpec extends AnyFlatSpec with Matchers with ShownFrames with ReleasesStateManagers:

  private val scale    = FrameCountBaseline.DeviceScale
  private val widthPx  = math.ceil(FrameCountScenarios.LogicalWidthPx * scale).toInt
  private val heightPx = math.ceil(FrameCountScenarios.LogicalHeightPx * scale).toInt

  final private class Loop(window: Window) extends FrameCountScenarios.SurfaceFrames:
    private val caches = FrameCountScenarios.pinnedInterCaches()
    private val screen = ScreenIdentity(this)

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

    def render(state: AppState, damage: Damage): FrameCounts =
      window
        .draw(settings)(FrameCountScenarios.planFrame(state, damage, _, caches, screen))
        .fold(reason => fail(s"no GL frame: $reason"), identity)
      window.present()
      caches.frameCounters.lastFrame

  private def session(window: Window): Unit =
    val _ = FrameCountScenarios.surfaceScenarios(() => Loop(window))

  "The window scenarios" should "show the same pixels whether presents are partial or whole" taggedAs SdlNativeTest in {
    val full = run(count = 1, tellsAge = false, widthPx, heightPx)(session)
    List(1, 2, 3).foreach { count =>
      val partial = run(count, tellsAge = true, widthPx, heightPx)(session)
      withClue(s"$count buffers: ") {
        partial.shown should have size full.shown.size.toLong
        differences(full.shown, partial.shown, widthPx, heightPx) shouldBe empty
        partial.changes.count(_.isDefined) should be > 0
      }
    }
  }
