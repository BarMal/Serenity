package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.diagnostics.{FrameCounter, FrameCounts}
import com.serenity.keystroke.events.Event
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.manager.DamageProducer
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, Damage, SurfaceId}
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.layout.PixelRect
import org.scalatest.TestSuite
import org.scalatest.matchers.should.Matchers

/** A live session drawn over the pixels of its last frame, each frame held against one drawn from nothing. */
trait FramesFromNothing extends Matchers with ReleasesStateManagers:
  this: TestSuite =>

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  protected def withCorners(radiusPx: Int)(state: AppState): AppState =
    state.copy(persisted = state.persisted.copy(config = state.persisted.config.withUiCornerRadiusPx(radiusPx)))

  final protected class Session(
      deviceScale: Double = LaptopFrameBenchmarks.DeviceScale,
      prepare: AppState => AppState = identity
  ):
    private val (manager, _) = LaptopFrameBenchmarks.proseStateManager()
    private val frames =
      LaptopFrameBenchmarks.PersistingFrames(caches = manager.renderCaches, deviceScale = deviceScale)
    manager.updateState(prepare).unsafeRunSync()
    val _ = frames.render(state, Damage.Everything)

    def state: AppState = manager.getCurrentState.unsafeRunSync()

    def damageOf(event: Event): (Damage, FramePixels) =
      val before = state
      manager.applyEvent(event).unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      val damage = DamageProducer.forTransition(before, state)
      damage -> frames.render(state, damage)

    /** What the frame `event` makes sends to the screen, once it is known to hold every pixel that changed; `None` for
      * all of it.
      */
    def publishedBy(event: Event): Option[List[PixelRect]] =
      publishedSince(fromNothing(), damageOf(event)._2, s"$event")

    private def publishedSince(shown: FramePixels, drawn: FramePixels, change: String): Option[List[PixelRect]] =
      val published = frames.lastPlan.flatMap(_.repaintRegion)
      val changed   = LaptopFrameBenchmarks.differingPixels(shown, drawn)
      def sent(x: Int, y: Int): Boolean =
        val (left, top) = (math.floor(x / deviceScale).toInt, math.floor(y / deviceScale).toInt)
        published.forall(_.exists(_.intersects(PixelRect(left, top, 1, 1))))
      withClue(s"$change changed pixels it did not publish, publishing $published: ")(
        changed.find((x, y) => !sent(x, y)) shouldBe None
      )
      published

    def countsOf(event: Event): FrameCounts =
      frames.counting {
        val _ = damageOf(event)
        frames.lastFrame
      }

    /** The rows of text the frame `change` makes draws again. */
    def rowsDrawnBy(change: AppState => AppState): Long =
      val before = state
      manager.updateState(change).unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      frames.counting {
        val _ = frames.render(state, DamageProducer.forTransition(before, state))
        frames.lastFrame
      }(FrameCounter.RowsDrawn)

    /** Text that arrives in the document while something else has focus, `linesDown` from the first line shown. */
    def insertBehind(text: String, linesDown: Int = 5): Unit = changeBehind(linesDown)(_.insert(_, text))

    def deleteBehind(length: Int, linesDown: Int = 5): Unit =
      changeBehind(linesDown)((content, at) => content.delete(at, at + length))

    private def changeBehind(linesDown: Int)(change: (Rope, Int) => Option[Rope]): Unit =
      val before = state
      manager
        .updateState(now =>
          now.copy(persisted = now.persisted.copy(buffers = now.persisted.buffers.map { (id, buffer) =>
            val line    = buffer.viewport.topLine + linesDown
            val content = buffer.document.content
            val edited  = change(content, content.lineColumnToOffset(line, 0)).getOrElse(content)
            id -> buffer.copy(document = buffer.document.copy(content = edited))
          }))
        )
        .unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      val drawn = frames.render(state, DamageProducer.forTransition(before, state))
      whereDiffering(drawn) shouldBe None

    /** A change to the whole state, drawn and held against a frame from nothing below `topPx` of the canvas. */
    def shouldDrawChangeAsFromNothing(label: String, topPx: Int = 0)(change: AppState => AppState): Unit =
      val before = state
      manager.updateState(change).unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      val drawn = frames.render(state, DamageProducer.forTransition(before, state))
      withClue(s"$label: ")(whereDiffering(drawn, topPx = topPx) shouldBe None)

    def fromNothing(lifted: Set[SurfaceId] = Set.empty): FramePixels =
      LaptopFrameBenchmarks
        .PersistingFrames(caches = TestMeasure.renderCaches(), deviceScale = deviceScale)
        .render(state, Damage.Everything, lifted)

    /** The frame that starts leaving out the panel `id`, held against one drawn from nothing without it. */
    def lift(id: SurfaceId): Unit =
      withClue(s"lifting $id changed nothing: ")(
        LaptopFrameBenchmarks.differingPixels(fromNothing(), fromNothing(Set(id))) should not be empty
      )
      steppingTo(Set(id), Damage.Surface(id), fromNothing(), s"lifting $id")

    /** The frame that takes the panel `id` back in. */
    def putBack(id: SurfaceId): Unit =
      steppingTo(Set.empty, Damage.Surface(id), fromNothing(Set(id)), s"putting $id back")

    /** The frame `event` makes while the panel `id` is left out. */
    def whileLifted(id: SurfaceId)(event: Event): Unit =
      val shown  = fromNothing(Set(id))
      val before = state
      manager.applyEvent(event).unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      steppingTo(Set(id), DamageProducer.forTransition(before, state), shown, s"$event with $id lifted")

    /** The lifted panel `id` painted over the page that leaves it out, held against a frame that has it. */
    def paintedOverPage(id: SurfaceId): Unit =
      withClue(s"$id painted over its page: ")(whereDiffering(frames.paintLifted(state, id)) shouldBe None)

    private def steppingTo(lifted: Set[SurfaceId], damage: Damage, shown: FramePixels, change: String): Unit =
      val drawn = frames.render(state, damage, lifted)
      withClue(s"$change: ")(whereDiffering(drawn, lifted) shouldBe None)
      val _ = publishedSince(shown, drawn, change)

    private def whereDiffering(drawn: FramePixels, lifted: Set[SurfaceId] = Set.empty, topPx: Int = 0): Option[String] =
      val pixels = LaptopFrameBenchmarks.differingPixels(drawn, fromNothing(lifted)).filter(_._2 >= topPx * deviceScale)
      Option.when(pixels.nonEmpty) {
        val (xs, ys) = pixels.unzip
        s"${pixels.size} pixels, x ${xs.min} to ${xs.max}, y ${ys.min} to ${ys.max}"
      }

    def shouldDrawAsFromNothing(events: List[Event]): Unit =
      events.zipWithIndex.foreach { (event, index) =>
        val (_, drawn) = damageOf(event)
        withClue(s"after event ${index + 1}, $event: ")(
          whereDiffering(drawn) shouldBe None
        )
      }
