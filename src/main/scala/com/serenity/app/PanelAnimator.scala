package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.state.models.SurfaceId
import com.serenity.ui.animation.{AnimationPose, PanelMove}
import com.serenity.ui.renderer.CaretPaint
import com.serenity.ui.skia.MovingPanel
import org.jetbrains.skia.Rect

/** A panel kept off the page while it moves: its picture `atRest`, the pose it is in, and the move that takes it where
  * it is going. `scale` is the device pixels of a logical one.
  */
final private[app] case class LiftedPanel(
    id: SurfaceId,
    atRest: MovingPanel,
    pose: AnimationPose,
    move: PanelMove,
    scale: Double
):

  def leaving: Boolean = move.to != AnimationPose.Rest

  def settled: Boolean = pose == move.to

  def shown: MovingPanel =
    val rest   = atRest.area
    val width  = rest.getWidth * pose.scale
    val height = rest.getHeight * pose.scale
    val left   = rest.getLeft + (rest.getWidth - width) / 2 + (pose.offsetX * scale).toFloat
    val top    = rest.getTop + (rest.getHeight - height) / 2 + (pose.offsetY * scale).toFloat
    atRest.copy(area = Rect.Companion.makeXYWH(left, top, width, height), opacity = pose.opacity, rest = Some(rest))

/** Where an animator shows its panel. */
trait PanelStage:

  /** Shows the panel as it is now; done once it is on screen. */
  def present(): IO[Unit]

  /** `panel` is no longer shown, and never will be again. */
  def release(panel: MovingPanel): Unit

/** Holds the one panel an animation has lifted off the page. The painter lifts it, changes it and puts it back; the
  * clock poses it from a fiber of its own; the presenter asks for it on the render thread.
  *
  * A panel that has settled where it belongs stays lifted until the painter next paints: it looks the same either way,
  * so nothing has to ask for a frame.
  */
final class PanelAnimator(stage: PanelStage):

  private val lifted = new AtomicReference(Option.empty[LiftedPanel])

  private[app] def current: Option[LiftedPanel] = lifted.get

  def shown: Option[MovingPanel] = lifted.get.map(_.shown)

  private[app] def lift(panel: LiftedPanel): Unit =
    lifted.getAndSet(Some(panel)).foreach(old => stage.release(old.atRest))

  /** Takes the panel off the screen; the page has it, or it is gone. */
  private[app] def drop(): Unit = lifted.getAndSet(None).foreach(old => stage.release(old.atRest))

  /** Changes the panel wherever the clock has it by now, or says that it has gone. */
  private[app] def change(next: LiftedPanel => LiftedPanel): Boolean =
    val before = lifted.getAndUpdate(_.map(next))
    before.map(_.atRest).filterNot(old => before.exists(next(_).atRest.picture eq old.picture)).foreach(stage.release)
    before.isDefined

  private[app] def showCarets(carets: List[CaretPaint]): Unit =
    val _ = change(panel => panel.copy(atRest = panel.atRest.copy(carets = carets)))

  /** The clock's sink: each pose is on screen before the next is asked for. */
  def onPose(pose: Option[AnimationPose]): IO[Unit] =
    pose.fold(IO(ended()))(next =>
      IO(lifted.updateAndGet(_.map(_.copy(pose = next)))).flatMap(now => stage.present().whenA(now.isDefined))
    )

  /** An end can be of a move since turned round, whose panel then is not where its new move takes it. */
  private def ended(): Unit =
    lifted
      .getAndUpdate(_.filterNot(panel => panel.leaving && panel.settled))
      .filter(panel => panel.leaving && panel.settled)
      .foreach(panel => stage.release(panel.atRest))

  def skipToEnd: IO[Unit] =
    IO(lifted.updateAndGet(_.map(panel => panel.copy(pose = panel.move.to)))).flatMap(now =>
      stage.present().whenA(now.isDefined)
    )
