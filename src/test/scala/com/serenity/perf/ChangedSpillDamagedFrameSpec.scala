package com.serenity.perf

import java.awt.image.BufferedImage

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{DeleteBackward, Event, InsertChar}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.TestMeasure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A redrawn row whose ink reaches into a kept row beside it must leave that row as a frame drawn from scratch shows
  * it: the ink it no longer reaches there gone, and the ink it now reaches there drawn (#2882). Box-drawing verticals
  * fill their row's height, so their antialiased ink reaches a device pixel into the rows above and below.
  */
class ChangedSpillDamagedFrameSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def differingPixels(a: BufferedImage, b: BufferedImage): IndexedSeq[(Int, Int)] =
    val width   = a.getWidth
    val pixelsA = a.getRGB(0, 0, width, a.getHeight, null, 0, width)
    val pixelsB = b.getRGB(0, 0, width, b.getHeight, null, 0, width)
    pixelsA.indices.filter(index => pixelsA(index) != pixelsB(index)).map(index => (index % width, index / width))

  // Each edit follows one already made, so the buffer is modified before it and its pane's header stays as it was.
  private def afterAnEdit(event: Event)(fixture: SplitPaneFixture): (AppState, AppState) =
    val _ = fixture.transition(InsertChar('\u2502'))
    fixture.transition(event)

  private val steps: List[(String, SplitPaneFixture => (AppState, AppState))] = List(
    "one more vertical in a row" -> afterAnEdit(InsertChar('\u2502')),
    "one vertical less in a row" -> afterAnEdit(DeleteBackward),
    // The first edit marks the buffer modified, which repaints its pane's header; the kept first row's ink reaches a
    // device pixel up into the header, which the repaint must leave as a frame drawn from scratch does.
    "the first edit, which repaints the pane's header" -> (_.transition(InsertChar('\u2502')))
  )

  steps.foreach { (name, step) =>
    s"A damaged frame after $name" should "equal a frame drawn from scratch, pixel for pixel" in {
      val (before, after) = step(SplitPaneFixture.open(2, SplitPaneFixture.boxDrawingLines))
      val damage          = DamageProducer.forTransition(before, after)
      damage should not be Damage.Everything

      val frames = LaptopFrameBenchmarks.PersistingFrames()
      val _      = frames.render(before, Damage.Everything)
      val drawn  = frames.render(after, damage).toImage
      val cold = LaptopFrameBenchmarks
        .renderedFrame(after, TestMeasure.renderCaches(), LaptopFrameBenchmarks.frameImage(), cursorVisible = false)
        .toImage

      val differing = differingPixels(drawn, cold)
      if differing.nonEmpty then println(FrameDifferencePicture.of(name, drawn, cold, differing))
      withClue(s"${differing.size} pixels differ on device rows ${differing.map(_._2).distinct.sorted.take(20)}: ") {
        differing shouldBe empty
      }
    }
  }
