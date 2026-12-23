package com.serenity.ui.layout

import java.awt.Font

import com.serenity.TestWorkspaceTrees
import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where an editor pane's text is painted, read from the scene a frame was painted from (#2971). */
class TextGeometrySpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val monoFont     = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val cellMetrics  = TestMeasure.cellMetrics(monoFont)
  private val viewportSize = ViewportSize(60, 12)
  private val paneId       = PaneId(0)
  private val bufferId     = BufferId(1)

  private def stateWith(content: String, config: AppConfig): AppState =
    val buffer = Buffer.fromString(bufferId, content)
    val base   = AppState.initial
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.light,
        config = config
      )
    )

  private def sceneOf(state: AppState): UiSceneSnapshot =
    TestMeasure
      .renderCaches()
      .authoritativeScene
      .forState(state, viewportSize, AwtFonts.spec(monoFont), AwtFonts.spec(monoFont))

  private val plain   = AppConfig.default.withoutStatusLine.withLineNumbers(false)
  private val wrapped = plain.withWordWrap(true).withWrapColumn(WrapColumn.Cells(10))

  private def caret(scene: UiSceneSnapshot, position: CursorPosition): Option[PixelRect] =
    TextGeometry.caretRect(scene, paneId, position, cellMetrics, measuresText = false)

  "TextGeometry.caretRect" should "place the caret where the renderer's caret placement does" in {
    val scene    = sceneOf(stateWith("alpha\nbeta gamma", plain))
    val snapshot = scene.textSnapshots(paneId)
    val rect     = scene.paneLayouts(paneId).contentRect
    val rows     = TextRowMetrics.forSnapshot(rect, cellMetrics, snapshot, measured = false)

    caret(scene, CursorPosition(1, 3)) shouldBe
      TextGeometry.caretPlacement(CursorPosition(1, 3), rect, cellMetrics, snapshot, rows).map(_._2)
  }

  it should "put a caret on a later visual row after a soft wrap, and higher on the earlier row when upstream" in {
    val scene      = sceneOf(stateWith("aaaa bbbb cccc dddd", wrapped))
    val downstream = caret(scene, CursorPosition(0, 10)).getOrElse(fail("no caret"))
    val upstream   = caret(scene, CursorPosition(0, 10, RowAffinity.Upstream)).getOrElse(fail("no caret"))

    upstream.yPx should be < downstream.yPx
  }

  it should "answer nothing for a line scrolled out of view" in {
    val content = (0 until 200).map(i => s"line $i").mkString("\n")
    caret(sceneOf(stateWith(content, plain)), CursorPosition(150, 0)) shouldBe None
  }

  "TextGeometry.rangeRects" should "give one rect per visual row a range covers, each on its caret's row" in {
    val scene = sceneOf(stateWith("aaaa bbbb cccc dddd", wrapped))
    val rects = TextGeometry.rangeRects(
      scene,
      paneId,
      CursorPosition(0, 2),
      CursorPosition(0, 12),
      cellMetrics,
      measuresText = false
    )
    val start = caret(scene, CursorPosition(0, 2)).getOrElse(fail("no caret"))
    val end   = caret(scene, CursorPosition(0, 12)).getOrElse(fail("no caret"))

    rects.map(_.yPx).distinct.size shouldBe rects.size
    rects.size should be >= 2
    rects.head.xPx shouldBe start.xPx
    def middle(caret: PixelRect): Int = caret.yPx + caret.heightPx / 2
    middle(start) should (be >= rects.head.yPx and be < rects.head.bottomPx)
    middle(end) should (be >= rects.last.yPx and be < rects.last.bottomPx)
    rects.zip(rects.drop(1)).foreach((above, below) => below.yPx shouldBe above.bottomPx)
    rects.last.xPx + rects.last.widthPx shouldBe end.xPx
  }

  it should "give nothing for an empty range or one scrolled out of view" in {
    val content = (0 until 200).map(i => s"line $i").mkString("\n")
    val scene   = sceneOf(stateWith(content, plain))
    TextGeometry.rangeRects(scene, paneId, CursorPosition(1, 2), CursorPosition(1, 2), cellMetrics, false) shouldBe Nil
    TextGeometry.rangeRects(
      scene,
      paneId,
      CursorPosition(150, 0),
      CursorPosition(151, 0),
      cellMetrics,
      false
    ) shouldBe Nil
  }

  "TextGeometry.positionAt" should "find the position whose caret a point lands on" in {
    val scene = sceneOf(stateWith("alpha\nbeta gamma", wrapped))
    List(CursorPosition(0, 0), CursorPosition(1, 3), CursorPosition(1, 6)).foreach { position =>
      val at = caret(scene, position).getOrElse(fail(s"no caret at $position"))
      TextGeometry.positionAt(scene, paneId, at.xPx, at.yPx + at.heightPx / 2, cellMetrics, false) shouldBe
        Some(position.downstream)
    }
  }

  "TextGeometry.visibleRows" should "list the painted rows in order, each with its document span and rect" in {
    val scene = sceneOf(stateWith("aaaa bbbb cccc dddd\nshort", wrapped))
    val rows  = TextGeometry.visibleRows(scene, paneId, cellMetrics, measuresText = false)

    rows.map(_.bufferLine).distinct shouldBe Vector(0, 1)
    rows.map(_.rect.yPx) shouldBe rows.map(_.rect.yPx).sorted
    rows.head.startColumn shouldBe 0
    rows.filter(_.bufferLine == 0).last.endColumn shouldBe "aaaa bbbb cccc dddd".length
    rows.foreach(row => row.caretXsPx.size shouldBe (row.endColumn - row.startColumn + 1))
  }
