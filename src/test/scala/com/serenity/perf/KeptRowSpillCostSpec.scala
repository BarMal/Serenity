package com.serenity.perf

import java.awt.image.BufferedImage

import cats.effect.unsafe.implicits.global
import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.{DeleteBackward, InsertChar}
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, StateManager}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.TestMeasure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A kept row is painted again beside a redrawn one only when its recorded ink reaches it, and a strip of it is
  * repaired only where the redrawn row's ink reaches (#2882). A row whose ink was never recorded may reach anywhere
  * beside it, so a pane that recorded none paid both on every keystroke: an e-reader pane laid out in columns, and any
  * pane showing a chapter ghost. Their rows' ink is recorded like any other pane's, so a keystroke draws only the rows
  * it changes, and the frame still equals one drawn from scratch.
  */
class KeptRowSpillCostSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def typingFrame(stateManager: StateManager): (Long, BufferedImage, BufferedImage) =
    val (before, after) = TypingTransition.of(stateManager)
    val damage          = DamageProducer.forTransition(before, after)
    damage should not be Damage.Everything
    val frames = LaptopFrameBenchmarks.PersistingFrames()
    val _      = frames.render(before, Damage.Everything)
    val (rows, drawn) = frames.counting {
      val pixels = frames.render(after, damage)
      (frames.lastFrame(FrameCounter.RowsDrawn), pixels.toImage)
    }
    (rows, drawn, fromScratch(after))

  private def fromScratch(state: AppState): BufferedImage =
    LaptopFrameBenchmarks
      .renderedFrame(state, TestMeasure.renderCaches(), LaptopFrameBenchmarks.frameImage(), cursorVisible = false)
      .toImage

  private def differing(a: BufferedImage, b: BufferedImage): Int =
    val width = a.getWidth
    val pa    = a.getRGB(0, 0, width, a.getHeight, null, 0, width)
    val pb    = b.getRGB(0, 0, width, b.getHeight, null, 0, width)
    pa.indices.count(index => pa(index) != pb(index))

  // The rows each keystroke changes: the e-reader paragraph reflows into twelve rows across its columns; the
  // single-column prose keystroke changes its own row and the two its paragraph rewraps.
  private val cases: List[(String, () => StateManager, Long)] = List(
    "an e-reader pane laid out in columns"                                                        ->
      (() => LaptopFrameBenchmarks.proseStateManager(config = EreaderTypingBenchmarks.config)._1) -> 12L,
    "a pane showing a chapter ghost"                                                                  ->
      (() => EreaderTypingBenchmarks.ghostedStateManager(EreaderTypingBenchmarks.singleColumnConfig)) -> 3L
  ).map { case ((name, manager), rows) => (name, manager, rows) }

  cases.foreach { (name, manager, changedRows) =>
    s"A typing frame in $name" should "draw only the rows the keystroke changes, when no kept row's ink reaches them" in {
      val (rows, _, _) = typingFrame(manager())
      rows shouldBe changedRows
    }

    it should "equal a frame drawn from scratch, pixel for pixel" in {
      val (_, drawn, cold) = typingFrame(manager())
      differing(drawn, cold) shouldBe 0
    }
  }

  "A typing frame in an e-reader pane whose rows reach into each other" should
    "equal a frame drawn from scratch, pixel for pixel, as a vertical is added and taken away" in {
      val lines        = (0 until 120).map(index => ("\u2502" * (index % 7 + 1)) + " row").mkString("\n")
      val columns      = AppConfig.conventional.withColumnMode(true).withWrapColumn(WrapColumn.Cells(40))
      val (manager, _) = LaptopFrameBenchmarks.stateManagerHolding(lines, columns, cursorLine = 30, cursorColumn = 0)
      manager.applyEvent(InsertChar('\u2502')).unsafeRunSync()
      val frames = LaptopFrameBenchmarks.PersistingFrames()
      val first  = manager.getCurrentState.unsafeRunSync()
      val _      = frames.render(first, Damage.Everything)
      val _ = List(InsertChar('\u2502'), DeleteBackward).foldLeft(first) { (state, event) =>
        manager.applyEvent(event).unsafeRunSync()
        val next  = manager.getCurrentState.unsafeRunSync()
        val drawn = frames.render(next, DamageProducer.forTransition(state, next)).toImage
        withClue(s"after $event: ")(differing(drawn, fromScratch(next)) shouldBe 0)
        next
      }
    }
