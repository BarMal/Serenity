package com.serenity.ui.renderer

import com.serenity.config.{AppConfig, LineNumberSide}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{MockRenderSurface, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame builds each line-number counter's row bands once and hands them to the looks, the kept bands, the spill
  * guards and the painter alike (a typing frame built them three times). What each reads has to be what the per-call
  * helpers gave: the references below are those helpers as they were, run over both counters of a real pane.
  */
class FrameCounterBandsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val monoFont     = TestFontSpecs.logical("Monospaced", 12)
  private val cellMetrics  = TestMeasure.cellMetrics(monoFont)
  private val viewportSize = ViewportSize(120, 30)
  private val paneId       = PaneId(0)
  private val bufferId     = BufferId(1)

  private val text = (0 until 200).map(i => s"line $i " + ("word " * (i % 17))).mkString("\n")

  private def state: AppState =
    val base   = AppState.initial
    val config = AppConfig.default.withoutStatusLine.withLineNumbers(true).withWordWrap(true)
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> Buffer.fromString(bufferId, text)),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.light,
        config = config.withLineNumberLayout(config.lineNumberLayout.copy(side = LineNumberSide.Both))
      )
    )

  private def contextAndPlan(appState: AppState): (RenderContext, EditorPaneRenderPlan) =
    val caches  = TestMeasure.renderCaches()
    val surface = new MockRenderSurface(viewportSize.width, viewportSize.height)
    val context = RenderContext(
      surface = surface,
      layout = CalculatedLayout(editorPanelRect = LayoutRect(0, 0, surface.width, surface.height)),
      codeFont = monoFont,
      textFont = monoFont,
      uiFont = monoFont,
      cellMetrics = cellMetrics,
      uiMetrics = cellMetrics,
      caches = caches
    )
    val scene = caches.authoritativeScene.forState(appState, viewportSize, monoFont, monoFont)
    (context, RendererPaneSetup.prepareEditorPaneRenderPlan(appState, context, scene))

  private def countersOf(plan: EditorPaneRenderPlan): List[LayoutRect] =
    plan.paneLayouts.get(paneId).toList.flatMap(pane => pane.lineNumberRect.toList ++ pane.rightLineNumberRect.toList)

  private def snapshotOf(plan: EditorPaneRenderPlan): TextLayoutSnapshot =
    plan.snapshots.getOrElse(paneId, fail("expected a snapshot"))

  private def reach(appState: AppState): Int = math.ceil(SurfaceTextInset.px(appState.persisted.config)).toInt

  /** `RendererGutter.keptRowBands` before the frame shared its bands. */
  private def referenceKept(appState: AppState, bands: Vector[PixelRect], rows: Repaint[Int]): List[PixelRect] =
    if rows.everything then Nil
    else
      bands.toList.zipWithIndex.collect {
        case (band, row) if !rows.includes(row) && band.heightPx > 0 =>
          band.copy(xPx = band.xPx - reach(appState), widthPx = band.widthPx + 2 * reach(appState))
      }

  /** `RendererGutter.spillGuardBands` before the frame shared its bands. */
  private def referenceGuards(appState: AppState, bands: Vector[PixelRect], rows: Repaint[Int]): List[PixelRect] =
    if rows.everything then Nil
    else
      bands.indices.toList.collect {
        case row if row > 0 && !rows.includes(row) && rows.includes(row - 1) && bands(row).heightPx > 0 =>
          val band = bands(row)
          band.copy(
            xPx = band.xPx - reach(appState),
            widthPx = band.widthPx + 2 * reach(appState),
            heightPx = band.heightPx.min(2)
          )
      }

  private def repaintsOf(rowCount: Int): List[Repaint[Int]] =
    Repaint.all[Int] :: Repaint.only(Set.empty[Int]) :: (0 until 20).toList.map { seed =>
      val random = new scala.util.Random(seed)
      Repaint.only((0 until rowCount).filter(_ => random.nextInt(4) == 0).toSet)
    }

  "The pane" should "have a counter on each side, each of several rows" in {
    val (_, plan) = contextAndPlan(state)
    countersOf(plan).size shouldBe 2
    snapshotOf(plan).visualLines.size should be > 3
  }

  "A frame's counter bands" should "hold each pane's counters, left then right, over the plan's snapshot" in {
    val (context, plan) = contextAndPlan(state)
    val counters        = FrameCounterBands.of(state, context, plan).of(paneId)

    counters.map(_.rect) shouldBe countersOf(plan)
    every(counters.map(_.snapshot eq snapshotOf(plan))) shouldBe true
  }

  it should "hold no counters for a pane the plan does not lay out, or with line numbers off" in {
    val (context, plan) = contextAndPlan(state)
    FrameCounterBands.of(state, context, plan).of(PaneId(7)) shouldBe empty

    val off               = state.copy(persisted = state.persisted.copy(config = AppConfig.default.withLineNumbers(false)))
    val (offContext, offPlan) = contextAndPlan(off)
    FrameCounterBands.of(off, offContext, offPlan).of(paneId) shouldBe empty
  }

  it should "give each counter the row bands the per-call helper gave" in {
    val (context, plan) = contextAndPlan(state)
    FrameCounterBands.of(state, context, plan).of(paneId).foreach { counter =>
      counter.rowBands shouldBe RendererGutter.counterRowBands(state, context, paneId, snapshotOf(plan), counter.rect)
    }
  }

  it should "give each counter the kept bands and spill guards the per-call helpers gave, for every repaint" in {
    val (context, plan) = contextAndPlan(state)
    FrameCounterBands.of(state, context, plan).of(paneId).foreach { counter =>
      val bands = RendererGutter.counterRowBands(state, context, paneId, snapshotOf(plan), counter.rect)
      repaintsOf(snapshotOf(plan).visualLines.size).foreach { rows =>
        withClue(s"rows $rows: ") {
          counter.keptBands(rows) shouldBe referenceKept(state, bands, rows)
          counter.spillGuards(rows) shouldBe referenceGuards(state, bands, rows)
        }
      }
    }
  }

  it should "build a counter afresh for a snapshot other than the one the frame was built over" in {
    val (context, plan) = contextAndPlan(state)
    val frame           = FrameCounterBands.of(state, context, plan)
    val rect            = countersOf(plan).headOption.getOrElse(fail("expected a counter"))
    val (_, otherPlan)  = contextAndPlan(state)
    val other           = snapshotOf(otherPlan)

    frame.counter(state, context, paneId, snapshotOf(plan), rect) should be theSameInstanceAs frame.of(paneId).head
    val fresh = frame.counter(state, context, paneId, other, rect)
    fresh.snapshot should be theSameInstanceAs other
    fresh.rowBands shouldBe RendererGutter.counterRowBands(state, context, paneId, other, rect)
  }

  "With no frame's bands" should "build each counter it is asked for" in {
    val (context, plan) = contextAndPlan(state)
    val rect            = countersOf(plan).headOption.getOrElse(fail("expected a counter"))
    FrameCounterBands.empty.counter(state, context, paneId, snapshotOf(plan), rect).rowBands shouldBe
      RendererGutter.counterRowBands(state, context, paneId, snapshotOf(plan), rect)
  }
