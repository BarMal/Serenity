package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.diagnostics.{FrameCounter, FrameCounts}
import com.serenity.keystroke.events.{DeleteBackward, InsertChar}
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, StateManager}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ArgbPixels, ReleasesStateManagers, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A kept row is painted again beside a redrawn one only when its recorded ink reaches it, and a strip of it is
  * repaired only where the redrawn row's ink reaches (#2882). A row whose ink was never recorded may reach anywhere
  * beside it, so a pane that recorded none paid both on every keystroke: an e-reader pane laid out in columns, and any
  * pane showing a chapter ghost. Their rows' ink is recorded like any other pane's, so a keystroke draws only the rows
  * it changes, and the frame still equals one drawn from scratch.
  */
class KeptRowSpillCostSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private def typingFrame(stateManager: StateManager): (FrameCounts, ArgbPixels, ArgbPixels) =
    val (before, after) = TypingTransition.of(stateManager)
    val damage          = DamageProducer.forTransition(before, after)
    damage should not be Damage.Everything
    val frames = PinnedLaptopFonts.frames()
    val _      = frames.render(before, Damage.Everything)
    val (counts, drawn) = frames.counting {
      val pixels = frames.render(after, damage)
      (frames.lastFrame, pixels.pixels)
    }
    (counts, drawn, PinnedLaptopFonts.coldFrame(after).pixels)

  /** A typing frame once typing has gone back and forth, as the benchmark times it: the first keystroke reflows its
    * paragraph into rows no earlier frame painted, whose ink is unknown until then, so it may repair beside them.
    */
  private def steadyTypingFrame(stateManager: StateManager): FrameCounts =
    val (before, after) = TypingTransition.of(stateManager)
    val forward         = DamageProducer.forTransition(before, after)
    val backward        = DamageProducer.forTransition(after, before)
    val frames          = PinnedLaptopFonts.frames()
    val _               = frames.render(before, Damage.Everything)
    val _               = frames.render(after, forward)
    val _               = frames.render(before, backward)
    frames.counting {
      val _ = frames.render(after, forward)
      frames.lastFrame
    }

  private def fromScratch(state: AppState): ArgbPixels =
    LaptopFrameBenchmarks
      .renderedFrame(state, TestMeasure.renderCaches(), LaptopFrameBenchmarks.frameImage(), cursorVisible = false)
      .pixels

  private def differing(a: ArgbPixels, b: ArgbPixels): Int =
    val pa = a.argb.map(0xff000000 | _ & 0xffffff)
    val pb = b.argb.map(0xff000000 | _ & 0xffffff)
    pa.indices.count(index => pa(index) != pb(index))

  // The rows each keystroke changes: the e-reader paragraph reflows into twenty-one rows over two of its columns; the
  // single-column prose keystroke pushes a word onto the next row, and the rows its paragraph moves along the line draw
  // as they did and are kept.
  private val EreaderTypingLine = 152

  private val cases: List[(String, () => StateManager, Long)] = List(
    "an e-reader pane laid out in columns" ->
      (() =>
        LaptopFrameBenchmarks
          .proseStateManager(
            config = PinnedLaptopFonts.in(EreaderTypingBenchmarks.config),
            cursorLine = EreaderTypingLine,
            grid = PinnedLaptopFonts.grid
          )
          ._1
      ) -> 21L,
    "a pane showing a chapter ghost" ->
      (() =>
        EreaderTypingBenchmarks.ghostedStateManager(
          PinnedLaptopFonts.in(EreaderTypingBenchmarks.singleColumnConfig),
          PinnedLaptopFonts.grid
        )
      ) -> 2L
  ).map { case ((name, manager), rows) => (name, manager, rows) }

  cases.foreach { (name, manager, changedRows) =>
    s"A typing frame in $name" should "draw only the rows the keystroke changes, when no kept row's ink reaches them" in {
      val (counts, _, _) = typingFrame(manager())
      counts(FrameCounter.RowsDrawn) shouldBe changedRows
    }

    it should "repair no strip of a kept row once typing is under way, as no redrawn row's ink reaches one" in {
      steadyTypingFrame(manager())(FrameCounter.SpillRepairs) shouldBe 0L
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
        val drawn = frames.render(next, DamageProducer.forTransition(state, next)).pixels
        withClue(s"after $event: ")(differing(drawn, fromScratch(next)) shouldBe 0)
        next
      }
    }
