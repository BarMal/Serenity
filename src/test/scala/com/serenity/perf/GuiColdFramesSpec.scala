package com.serenity.perf

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The cold frames of a buffer switch as the graphical app draws them, counting a long document's rows for its
  * scrollbar after the frame rather than inside it; `buffers.switch_cold_frame.*` keep counting inside it, as the
  * terminal does.
  */
class GuiColdFramesSpec extends AnyFlatSpec with Matchers:

  private lazy val rows = GuiColdFrames.benchmarks

  "The graphical cold-frame rows" should "be one twin of each terminal cold-frame row" in {
    rows.map(_.name).toSet shouldBe
      (for
        open <- List(1, 20)
        kind <- List("code", "prose")
      yield s"skia.buffers.gui_cold_frame.open_$open.$kind").toSet
  }

  it should "be judged by the nightly ABBA rather than the per-PR gate" in {
    rows.map(_.name).filterNot(PerfGateExclusions.covers) shouldBe empty
  }

  it should "verify, and then run once, without failing" in
    rows.foreach { row =>
      row.prepareCall()
      noException should be thrownBy row.verify()
      row.prepareCall()
      noException should be thrownBy row.run()
    }

  "A graphical cold frame of a long document" should "wrap fewer lines than one counting its rows inside itself" in {
    val (later, inside) = GuiColdFrames.wrapsLaterAndInside(MultiBufferFixture.Kind.Prose)

    later should be < inside
  }
