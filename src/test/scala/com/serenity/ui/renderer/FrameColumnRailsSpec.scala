package com.serenity.ui.renderer

import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{MockRenderSurface, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame builds each e-reader column's rail bands once and hands them to the planner and the painter alike (the
  * ereader typing frame built them four times). What the frame reads from them has to be what the per-call helpers
  * gave: the references below are those helpers as they were, run over every column of a real e-reader page.
  */
class FrameColumnRailsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val monoFont     = TestFontSpecs.logical("Monospaced", 12)
  private val cellMetrics  = TestMeasure.cellMetrics(monoFont)
  private val viewportSize = ViewportSize(180, 24)
  private val paneId       = PaneId(0)
  private val bufferId     = BufferId(1)

  private val prose =
    (0 until 120).map(i => s"Paragraph $i " + ("word " * (i % 23))).mkString("\n")

  private def state: AppState =
    val base = AppState.initial
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> Buffer.fromString(bufferId, prose)),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.light,
        config = AppConfig.default.withoutStatusLine
          .withLineNumbers(true)
          .withWordWrap(true)
          .withColumnMode(true)
          .withWrapColumn(WrapColumn.Cells(40))
      )
    )

  private def contextAndPlan: (RenderContext, EditorPaneRenderPlan) =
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
    val scene = caches.authoritativeScene.forState(state, viewportSize, monoFont, monoFont)
    (context, RendererPaneSetup.prepareEditorPaneRenderPlan(state, context, scene))

  /** `ColumnRails.keptBands` before the frame shared its bands. */
  private def referenceKept(
    context: RenderContext,
    rail: LayoutRect,
    snapshot: TextLayoutSnapshot,
    rows: Repaint[Int]
  ) =
    if rows.everything then Nil
    else
      ColumnRails.rowBands(context, rail, snapshot).toList.zipWithIndex.collect {
        case (band, row) if !rows.includes(row) => band
      }

  /** `ColumnRails.unownedBands` before the frame shared its bands. */
  private def referenceUnowned(context: RenderContext, rail: LayoutRect, snapshot: TextLayoutSnapshot) =
    PixelRect.uncoveredWithin(
      RendererChromePlan.pixelRectOf(context.cellMetrics)(rail),
      ColumnRails.rowBands(context, rail, snapshot).toList
    )

  private def repaintsOf(rowCount: Int): List[Repaint[Int]] =
    Repaint.all[Int] :: Repaint.only(Set.empty[Int]) :: (0 until 20).toList.map { seed =>
      val random = new scala.util.Random(seed)
      Repaint.only((0 until rowCount).filter(_ => random.nextInt(4) == 0).toSet)
    }

  private def columnsWithRails(plan: EditorPaneRenderPlan) =
    plan.columnSnapshotsFor(paneId).filter(_.gutterWidthCells > 0)

  "The page" should "have several columns, each with a rail of several rows" in {
    val (_, plan) = contextAndPlan
    columnsWithRails(plan).size should be > 1
    every(columnsWithRails(plan).map(_.snapshot.visualLines.size)) should be > 3
  }

  "A frame's column rails" should "hold one rail per column of each column pane, in the plan's order" in {
    val (context, plan) = contextAndPlan
    val contentRect     = plan.paneLayouts.getOrElse(paneId, fail("expected a pane layout")).contentRect
    val rails           = FrameColumnRails.of(context, plan).of(paneId)

    rails.map(_.placement) shouldBe plan.columnSnapshotsFor(paneId)
    rails.map(_.rect) shouldBe plan.columnSnapshotsFor(paneId).map(ColumnRails.railRect(contentRect, _))
  }

  it should "hold no rails for a pane that is not in column mode" in {
    val (context, plan) = contextAndPlan
    FrameColumnRails.of(context, plan).of(PaneId(7)) shouldBe empty
  }

  it should "give each column the bands of its rows the per-call helper gave" in {
    val (context, plan) = contextAndPlan
    FrameColumnRails.of(context, plan).of(paneId).filter(_.placement.gutterWidthCells > 0).foreach { rail =>
      rail.rowBands shouldBe ColumnRails.rowBands(context, rail.rect, rail.placement.snapshot)
    }
  }

  it should "give each column the bands no row owns the per-call helper gave" in {
    val (context, plan) = contextAndPlan
    FrameColumnRails.of(context, plan).of(paneId).filter(_.placement.gutterWidthCells > 0).foreach { rail =>
      rail.unownedBands shouldBe referenceUnowned(context, rail.rect, rail.placement.snapshot)
    }
  }

  it should "give each column the kept bands the per-call helper gave, for every set of repainted rows" in {
    val (context, plan) = contextAndPlan
    FrameColumnRails.of(context, plan).of(paneId).filter(_.placement.gutterWidthCells > 0).foreach { rail =>
      repaintsOf(rail.placement.snapshot.visualLines.size).foreach { rows =>
        withClue(s"rows $rows: ")(
          rail.keptBands(rows) shouldBe referenceKept(context, rail.rect, rail.placement.snapshot, rows)
        )
      }
    }
  }
