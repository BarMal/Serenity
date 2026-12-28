package com.serenity

import com.serenity.state.models.*
import com.serenity.testkit.{ActivePane, TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A prose buffer's rows are as tall as its own font's line, which can be shorter than the grid's cell, the code
  * font's: Courier Prime at 12 pt gives 15 px rows on Monaspace Neon's 16 px cells, as does any prose font set smaller
  * than the code font. Such a pane shows more rows than it has cells, and every row it shows is numbered, the last ones
  * included.
  */
class LineNumberShortRowsSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val viewport   = ViewportSize(80, 24)
  private val codeFont   = TestFontSpecs.logical("Monospaced", 12f)
  private val shortProse = TestFontSpecs.logical("SansSerif", 9f)
  private val tallProse  = TestFontSpecs.logical("SansSerif", 16f)
  private val cells      = TestMeasure.cellMetrics(codeFont)

  private def rowOf(prose: FontSpec): Int = TestMeasure.cellMetrics(prose).lineHeight

  private def proseState(lineCount: Int, topLine: Int): AppState =
    val buffer = Buffer
      .fromString(BufferId(1), (1 to lineCount).map(line => s"prose$line").mkString("\n"))
      .copy(viewport = Viewport(topLine = topLine, leftColumn = 0, visibleLines = 10, visibleColumns = 20))
    val base = AppState.initial(com.serenity.config.AppConfig.conventional)
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = Layout(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(TestWorkspaceTrees.linear(PaneId(0)))
        ),
        theme = Theme.light
      )
    )

  private def render(state: AppState, proseFont: FontSpec): MockRenderSurface =
    val surface = new MockRenderSurface(80, 24)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      viewport,
      codeFont,
      proseFont,
      cells,
      None,
      TestMeasure.renderCaches()
    )
    surface

  private def counterCells(state: AppState): Int =
    ActivePane.of(state, LayoutEngine.calculateLayout(state, viewport)).lineNumberRect.fold(0)(_.height)

  /** The buffer lines whose text the frame drew, and the line numbers it drew. */
  private def drawn(surface: MockRenderSurface): (Set[Int], Set[Int]) =
    val runs = surface.drawRunPxCalls.map(_.s.trim)
    (
      runs.collect { case text if text.startsWith("prose") => text.stripPrefix("prose").toInt }.toSet,
      runs.collect { case digits if digits.nonEmpty && digits.forall(_.isDigit) => digits.toInt }.toSet
    )

  "A pane whose rows are shorter than its cells" should "number every row it shows" in {
    val state                 = proseState(lineCount = 200, topLine = 0)
    val (shownLines, numbers) = drawn(render(state, shortProse))

    withClue(s"rows of ${rowOf(shortProse)}px on cells of ${cells.lineHeight}px: ") {
      shownLines.size should be > counterCells(state)
      numbers shouldBe shownLines
    }
  }

  it should "number every row it shows once scrolled down a line" in {
    val state                 = proseState(lineCount = 200, topLine = 1)
    val (shownLines, numbers) = drawn(render(state, shortProse))

    withClue(s"rows of ${rowOf(shortProse)}px on cells of ${cells.lineHeight}px: ") {
      shownLines.min shouldBe 2
      shownLines.size should be > counterCells(state)
      numbers shouldBe shownLines
    }
  }

  "A pane whose rows are taller than its cells" should "number exactly the rows it shows" in
    List(0, 1).foreach { topLine =>
      val state                 = proseState(lineCount = 200, topLine = topLine)
      val (shownLines, numbers) = drawn(render(state, tallProse))

      withClue(s"rows of ${rowOf(tallProse)}px on cells of ${cells.lineHeight}px, top line $topLine: ") {
        shownLines.min shouldBe topLine + 1
        shownLines.size should be < counterCells(state)
        numbers shouldBe shownLines
      }
    }
