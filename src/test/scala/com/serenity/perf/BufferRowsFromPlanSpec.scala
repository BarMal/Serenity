package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.Enter
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, BufferId, Damage}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The rows a frame repaints for [[Damage.BufferRowsFrom]] (#3182): every row shown from its line down, and none above;
  * on an image whose frame has just reflowed below an Enter, those rows are dirty already, so it adds none.
  */
class BufferRowsFromPlanSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  // One row a line, so a row's index is its buffer line.
  private val text = (0 until 200).map(line => s"line $line").mkString("\n")

  private def bufferOf(state: AppState): BufferId = state.activeBuffer.map(_.id).getOrElse(fail("no active buffer"))

  private def dirtyRows(frames: LaptopFrameBenchmarks.PersistingFrames): Set[Int] =
    frames.lastPlan.flatMap(_.dirtyRowsByPane.values.headOption).getOrElse(fail("the frame was drawn without a plan"))

  "Damage from a line down" should "repaint every row shown from that line, and none above it" in {
    val (manager, _) = LaptopFrameBenchmarks.stateManagerHolding(text)
    val state        = manager.getCurrentState.unsafeRunSync()
    val frames       = LaptopFrameBenchmarks.PersistingFrames()
    val _            = frames.render(state, Damage.Everything)
    val _            = frames.render(state, Damage.BufferAll(bufferOf(state)))
    val everyRow     = dirtyRows(frames)
    val _            = frames.render(state, Damage.BufferRowsFrom(bufferOf(state), 10))
    val dirty        = dirtyRows(frames)
    everyRow.size should be > 20
    dirty should contain allElementsOf everyRow.filter(_ >= 10)
    dirty.filter(_ < 10) should (be(empty) or equal(Set(9)))
  }

  it should "repaint no more rows on an image that has just reflowed below an Enter" in {
    def plannedAfterEnter(extra: BufferId => Damage): Set[Int] =
      val (manager, _) = LaptopFrameBenchmarks.stateManagerHolding(text, cursorLine = 10, cursorColumn = 4)
      val before       = manager.getCurrentState.unsafeRunSync()
      val frames       = LaptopFrameBenchmarks.PersistingFrames()
      val _            = frames.render(before, Damage.Everything)
      manager.applyEvent(Enter).unsafeRunSync()
      val after  = manager.getCurrentState.unsafeRunSync()
      val damage = DamageProducer.forTransition(before, after)
      val _      = frames.render(after, cats.Monoid[Damage].combine(damage, extra(bufferOf(after))))
      dirtyRows(frames)
    plannedAfterEnter(id => Damage.BufferRowsFrom(id, 11)) shouldBe plannedAfterEnter(_ => Damage.Nothing)
  }
