package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{DeleteBackward, Event, InsertChar}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.Damage
import com.serenity.testkit.{ArgbPixels, ReleasesStateManagers, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A pane moves between the row-ink modes as its rows' ink changes, and every frame on the way must equal one drawn
  * from scratch: typed prose that no ink reaches out of (quiet), a box-drawing vertical typed into a row, whose ink
  * reaches a device pixel into the rows beside it (quiet to reaching), more typing while it is there (reaching), the
  * vertical taken away (reaching to quiet), and typing after that (quiet again).
  */
class RowInkModeTransitionSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private def differingPixels(a: ArgbPixels, b: ArgbPixels): IndexedSeq[(Int, Int)] =
    val width   = a.widthPx
    val pixelsA = a.argb.map(0xff000000 | _ & 0xffffff)
    val pixelsB = b.argb.map(0xff000000 | _ & 0xffffff)
    pixelsA.indices.filter(index => pixelsA(index) != pixelsB(index)).map(index => (index % width, index / width))

  private val keys: List[(String, Event)] =
    List(
      "a typed letter in prose"                -> InsertChar('e'),
      "another typed letter"                   -> InsertChar('r'),
      "a vertical typed into the row"          -> InsertChar('\u2502'),
      "a letter typed beside the vertical"     -> InsertChar('a'),
      "the letter taken back"                  -> DeleteBackward,
      "the vertical taken away"                -> DeleteBackward,
      "a letter typed once no ink reaches out" -> InsertChar('s'),
      "one more letter"                        -> InsertChar('t')
    )

  "Each damaged frame as a pane's rows change ink" should "equal a frame drawn from scratch, pixel for pixel" in {
    val fixture = SplitPaneFixture.open(2)
    val frames  = LaptopFrameBenchmarks.PersistingFrames()
    val _       = frames.render(fixture.current, Damage.Everything)
    keys.foreach { (name, key) =>
      val (before, after) = fixture.transition(key)
      val damage          = DamageProducer.forTransition(before, after)
      val drawn           = frames.render(after, damage).pixels
      val cold = LaptopFrameBenchmarks
        .renderedFrame(after, TestMeasure.renderCaches(), LaptopFrameBenchmarks.frameImage(), cursorVisible = false)
        .pixels
      val differing = differingPixels(drawn, cold)
      if differing.nonEmpty then println(FrameDifferencePicture.of(name, drawn, cold, differing))
      withClue(
        s"after $name, ${differing.size} pixels differ on rows ${differing.map(_._2).distinct.sorted.take(20)}: "
      ) {
        differing shouldBe empty
      }
    }
  }

  "Each damaged frame while fresh text rewraps a paragraph" should "equal a frame drawn from scratch, pixel for pixel" in {
    val fixture = SplitPaneFixture.open(2)
    val frames  = LaptopFrameBenchmarks.PersistingFrames()
    val _       = frames.render(fixture.current, Damage.Everything)
    BenchmarkFixtures.randomLetters(seed = 3102L).take(40).zipWithIndex.foreach { (letter, index) =>
      val (before, after) = fixture.transition(InsertChar(letter))
      val drawn           = frames.render(after, DamageProducer.forTransition(before, after)).pixels
      val cold = LaptopFrameBenchmarks
        .renderedFrame(after, TestMeasure.renderCaches(), LaptopFrameBenchmarks.frameImage(), cursorVisible = false)
        .pixels
      val differing = differingPixels(drawn, cold)
      if differing.nonEmpty then println(FrameDifferencePicture.of(s"keystroke $index", drawn, cold, differing))
      withClue(s"after keystroke $index ('$letter'), ${differing.size} pixels differ: ")(differing shouldBe empty)
    }
  }

  "Each damaged frame as a newly typed row's ink reaches the kept rows beside it" should
    "equal a frame drawn from scratch, pixel for pixel" in {
      val fixture = SplitPaneFixture.open(2)
      val frames  = LaptopFrameBenchmarks.PersistingFrames()
      val _       = frames.render(fixture.current, Damage.Everything)
      // Typed into the paragraph rather than on a new line: a new line moves every line after it, and the spelling marks
      // of moved lines stay where they were until the document is analysed again, which no frame plan decides.
      val typed: List[(String, Event)] =
        " gjy\u2502qp\u2502 gjy".toList.map(c => s"'$c' typed" -> InsertChar(c))
      typed.foreach { (name, key) =>
        val (before, after) = fixture.transition(key)
        val drawn           = frames.render(after, DamageProducer.forTransition(before, after)).pixels
        val cold = LaptopFrameBenchmarks
          .renderedFrame(after, TestMeasure.renderCaches(), LaptopFrameBenchmarks.frameImage(), cursorVisible = false)
          .pixels
        val differing = differingPixels(drawn, cold)
        if differing.nonEmpty then println(FrameDifferencePicture.of(name, drawn, cold, differing))
        withClue(s"after $name, ${differing.size} pixels differ: ")(differing shouldBe empty)
      }
    }
