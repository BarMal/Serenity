package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{InsertChar, PageDown, PageUp}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{Damage, PaneId}
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.renderer.{FramePlan, RowInkMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A pane whose every shown row is repainted keeps no row, so nothing kept can carry ink a redrawn row needs, and the
  * frame does none of the row-ink work kept rows call for. Every such frame, and the frames after it, must still equal
  * a frame drawn from scratch.
  */
class AllDirtyFramesSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  private def allDirtyPanes(plan: FramePlan): Set[PaneId] =
    plan.inkModes.collect { case (paneId, RowInkMode.AllDirty) => paneId }.toSet

  private def planOf(plan: Option[FramePlan]): FramePlan =
    plan.getOrElse(fail("the frame was drawn without a plan"))

  private def noRowInkWork(plan: FramePlan): Unit =
    val repaintedWhole = allDirtyPanes(plan)
    withClue(s"panes repainted whole ${repaintedWhole.mkString(", ")}: ") {
      repaintedWhole should not be empty
      plan.rowInk.keySet.intersect(repaintedWhole) shouldBe empty
      if plan.inkModes.values.forall(_ != RowInkMode.Reaching) then plan.repaintedChrome shouldBe empty
    }

  private def equalsScratch(label: String, drawn: FramePixels, scratch: FramePixels): Unit =
    val differing = LaptopFrameBenchmarks.differingPixels(drawn, scratch)
    withClue(s"$label: ${differing.size} pixels differ, first ${differing.take(8).mkString(" ")}: ") {
      differing shouldBe empty
    }

  private def sessionOf(panes: Int): MultiPaneSession =
    MultiPaneSession.open(
      panes,
      MultiBufferFixture.LaptopSize,
      PinnedLaptopFonts.in(AppConfig.conventional),
      PinnedLaptopFonts.grid
    )

  "A fresh PageDown frame" should "plan no row ink for the pane it repaints whole" in {
    val fixture = FreshPageDownFrames.fixture()
    val drawn   = fixture.draw()
    noRowInkWork(planOf(fixture.lastPlan))
    equalsScratch("the PageDown frame", drawn, LaptopFrameBenchmarks.rasterColdFrame(fixture.after))
  }

  List(1, 2, 4).foreach { panes =>
    s"A PageDown frame in a $panes-pane split" should "plan no row ink for the pane it repaints whole" in {
      val session = sessionOf(panes)
      val frames  = PinnedLaptopFonts.frames()
      val _       = frames.render(session.current, Damage.Everything)

      List("PageDown" -> PageDown, "PageUp" -> PageUp, "PageDown again" -> PageDown).foreach { (label, event) =>
        val (before, after) = session.transition(event)
        val drawn           = frames.render(after, DamageProducer.forTransition(before, after))
        withClue(s"$label: ")(noRowInkWork(planOf(frames.lastPlan)))
        equalsScratch(label, drawn, PinnedLaptopFonts.coldFrame(after))
      }
    }

    it should "remember what the pane it repainted whole spilled, and type into it as a frame from scratch would" in {
      val session                 = sessionOf(panes)
      val frames                  = PinnedLaptopFonts.frames()
      val _                       = frames.render(session.current, Damage.Everything)
      val (beforePage, afterPage) = session.transition(PageDown)
      val _                       = frames.render(afterPage, DamageProducer.forTransition(beforePage, afterPage))
      val paintedWhole            = allDirtyPanes(planOf(frames.lastPlan))

      // Nothing changed, so a pane is quiet only if every row the whole repaint drew had its spill remembered.
      val _     = frames.render(afterPage, Damage.Nothing)
      val modes = planOf(frames.lastPlan).inkModes
      paintedWhole.foreach(paneId => withClue(s"pane $paneId: ")(modes.get(paneId) shouldBe Some(RowInkMode.Quiet)))

      val (before, after) = session.transition(InsertChar('e'))
      equalsScratch(
        "the key typed after PageDown",
        frames.render(after, DamageProducer.forTransition(before, after)),
        PinnedLaptopFonts.coldFrame(after)
      )
    }
  }
