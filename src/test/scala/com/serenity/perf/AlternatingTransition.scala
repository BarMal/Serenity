package com.serenity.perf

import com.serenity.diagnostics.FrameCounter
import com.serenity.perf.LaptopFrameBenchmarks.given_Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.TestMeasure
import com.serenity.{FrameBackend, FramePixels}

/** One step of a transition and back again, each frame carrying the damage `damageOf` reports for its step -- computed
  * once up front, so the benchmark times the frame alone. `damageOf` is `DamageProducer.forTransition` except where a
  * spec shows that [[verify]] catches damage that is wrong.
  */
final private[perf] class AlternatingTransition(
    backend: FrameBackend,
    before: AppState,
    after: AppState,
    damageOf: (AppState, AppState) => Damage = DamageProducer.forTransition,
    presents: Boolean = false
):
  private val frames   = LaptopFrameBenchmarks.PersistingFrames(backend = backend, presents = presents)
  private val forward  = damageOf(before, after)
  private val backward = damageOf(after, before)
  private val steps    = Iterator.continually(List(after -> forward, before -> backward)).flatten
  val _                = frames.render(before, Damage.Everything)

  def forwardDamage: Damage = forward

  def nextFrame(): FramePixels = drawNext()._2

  /** The next frame with the state it shows. A check pairs each frame with this state rather than with its position, so
    * it holds after any number of timed frames, odd or even.
    */
  def drawNext(): (AppState, FramePixels) =
    val (state, damage) = steps.next()
    state -> frames.render(state, damage)

  /** Both damaged frames must match a frame drawn from scratch for the same state, pixel for pixel: a line number
    * repaints only with its own row (#1839), so no ink of it is left over a row that was kept. They must also redraw no
    * more than `maxRowsDrawn` rows, so damage that widens, or a row reuse that stops reusing, fails here rather than
    * showing up only as milliseconds.
    */
  def verify(name: String, maxRowsDrawn: Long): Unit =
    List.fill(2)(()).foreach { _ =>
      val ((expected, drawn), counts) = frames.counting((drawNext(), frames.lastFrame))
      val diff =
        LaptopFrameBenchmarks.differingPixels(
          drawn,
          LaptopColdFrames.of(backend, expected, TestMeasure.renderCaches(), cursorVisible = false)
        )
      assert(
        diff.isEmpty,
        s"$name: the damaged frame differs from a full frame in ${diff.size} pixels: ${diff.take(8).mkString(" ")}"
      )
      assert(
        counts(FrameCounter.RowsDrawn) <= maxRowsDrawn,
        s"$name: the damaged frame redrew ${counts(FrameCounter.RowsDrawn)} rows of " +
          s"${counts(FrameCounter.RowsDrawn) + counts(FrameCounter.RowsPreserved)}, more than the $maxRowsDrawn allowed"
      )
    }
