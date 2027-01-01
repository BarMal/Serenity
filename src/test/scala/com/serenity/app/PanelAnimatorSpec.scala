package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.state.models.SurfaceId
import com.serenity.ui.animation.{AnimationPose, PanelMove}
import com.serenity.ui.skia.MovingPanel
import org.jetbrains.skia.{Image, Rect, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PanelAnimatorSpec extends AnyFlatSpec with Matchers:

  private val id        = SurfaceId("palette")
  private val appearing = PanelMove.appearing(zoom = false)
  private val leaving   = PanelMove.leaving(zoom = false)
  private val midway    = AnimationPose(0f, 4f, 1f, 0.5f)

  private def picture(): MovingPanel =
    val surface = Surface.Companion.makeRasterN32Premul(8, 4)
    val image   = surface.makeImageSnapshot()
    surface.close()
    MovingPanel(image, Rect.Companion.makeXYWH(20f, 10f, 8f, 4f), opacity = 1f)

  final private class Rig:
    private val released = new AtomicReference(Vector.empty[Image])
    private val presents = new AtomicReference(0)

    val animator = PanelAnimator(new PanelStage:
      def present(): IO[Unit] = IO {
        val _ = presents.updateAndGet(_ + 1)
      }
      def release(panel: MovingPanel): Unit =
        val _ = released.updateAndGet(_ :+ panel.picture))

    def lifting(panel: MovingPanel, move: PanelMove): Unit =
      animator.lift(LiftedPanel(id, panel, move.from, move, scale = 2.0))

    def pose(next: Option[AnimationPose]): Unit = animator.onPose(next).unsafeRunSync()
    def releases: Vector[Image]                 = released.get
    def presented: Int                          = presents.get

  "A lifted panel" should "be shown where its pose puts it, in device pixels" in {
    val rig = new Rig
    rig.lifting(picture(), appearing)
    rig.pose(Some(AnimationPose(1f, 3f, 0.5f, 0.25f)))

    val shown = rig.animator.shown.getOrElse(fail("nothing shown"))
    shown.area shouldBe Rect.Companion.makeXYWH(20f + 2f + 2f, 10f + 1f + 6f, 4f, 2f)
    shown.opacity shouldBe 0.25f
    rig.presented shouldBe 1
  }

  it should "stay, settled in its place, once it has appeared" in {
    val rig = new Rig
    rig.lifting(picture(), appearing)
    rig.pose(Some(AnimationPose.Rest))
    rig.pose(None)

    rig.animator.current.map(_.settled) shouldBe Some(true)
    rig.animator.shown.map(_.area) shouldBe Some(Rect.Companion.makeXYWH(20f, 10f, 8f, 4f))
    rig.releases shouldBe empty
  }

  it should "be gone, its picture released, once it has left" in {
    val rig   = new Rig
    val panel = picture()
    rig.lifting(panel, leaving)
    rig.pose(Some(leaving.to))
    rig.animator.shown.map(_.opacity) shouldBe Some(0f)
    rig.pose(None)

    rig.animator.shown shouldBe None
    rig.releases shouldBe Vector(panel.picture)
  }

  it should "outlast the end of a move it has since been turned round from" in {
    val rig = new Rig
    rig.lifting(picture(), leaving)
    rig.pose(Some(leaving.to))
    rig.animator.change(_.copy(move = appearing)) shouldBe true
    rig.pose(None)

    rig.animator.current.map(_.settled) shouldBe Some(false)
  }

  it should "release the picture a new one takes the place of, and keep one that only moves" in {
    val rig           = new Rig
    val (first, next) = (picture(), picture())
    rig.lifting(first, appearing)
    rig.pose(Some(midway))
    rig.releases shouldBe empty
    rig.animator.change(_.copy(atRest = next)) shouldBe true

    rig.releases shouldBe Vector(first.picture)
    rig.animator.current.map(_.pose) shouldBe Some(midway)
  }

  it should "be taken to its end when the clock fails" in {
    val rig = new Rig
    rig.lifting(picture(), leaving)
    rig.pose(Some(midway))
    rig.animator.skipToEnd.unsafeRunSync()
    rig.pose(None)

    rig.animator.shown shouldBe None
    rig.presented shouldBe 2
  }

  "With nothing lifted, a pose" should "ask for no present" in {
    val rig = new Rig
    rig.pose(Some(midway))
    rig.presented shouldBe 0
  }
