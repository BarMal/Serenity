package com.serenity.state.manager

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.text.AllocationProbe
import com.serenity.ui.layout.{ViewportSize, WorkspaceNode, WorkspaceNodeId, WorkspaceTree}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every key typed mid-paragraph places the caret, and a novel's paragraph runs to thousands of characters. What the
  * placement allocates beyond a fixed amount grows with the paragraph only as far as its copies of it, so the growth
  * between a paragraph and one twice as long counts them.
  */
class CursorPlacementReadsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private val filler = (0 until 40).map(i => s"line $i of the chapter, short enough to sit on one row").toList

  private def stateWith(paragraph: String): AppState =
    val lines = filler.take(20) ++ (paragraph :: filler.drop(20))
    val caret = CursorPosition(20, 40)
    val plain = Buffer.fromString(bufferId, lines.mkString("\n"))
    val buffer = plain.copy(
      viewport = Viewport(topLine = 12, leftColumn = 0, visibleColumns = 80, visibleLines = 30),
      editing = EditingState(List(caret))
    )
    val base    = AppState.initial
    val surface = base.persisted.config.surfaceConfig.copy(wordWrapEnabled = true, typewriterScrollingEnabled = false)
    base.copy(
      persisted = base.persisted.copy(
        config = base.persisted.config.withSurfaceConfig(surface),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = base.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime.copy(viewportSize = Some(ViewportSize(90, 36)), anchorWraps = TestMeasure.anchorWraps())
    )

  /** What placing the caret on the first row of a paragraph of `words` words, as the input path does with its memo,
    * allocates.
    */
  private def placementBytes(words: Int): (Int, Long) =
    val paragraph = (0 until words).map(i => if i % 7 == 0 then "consectetur" else "word").mkString(" ")
    val state     = stateWith(paragraph)
    val buffer    = state.persisted.buffers(bufferId)
    val cursor    = buffer.editing.cursorPositions.head
    val cache     = TestMeasure.wrapCache()
    val memo      = PlacementMemo()
    val placed    = CursorViewport.adjustForCursor(buffer, state, cursor, cache, Some(memo))
    withClue("the caret should start mid-pane, where a key cannot move the view: ")(placed.topLine shouldBe 12)
    val bytes = AllocationProbe
      .allocatedBytes(CursorViewport.adjustForCursor(buffer, state, cursor, cache, Some(memo)))
      .getOrElse(cancel("this JVM does not count a thread's allocation"))
    (paragraph.length, bytes)

  "Placing the caret in a paragraph, as a key mid-pane does" should "copy the paragraph out of the document once" in {
    val (shortLength, shortBytes) = placementBytes(1_000)
    val (longLength, longBytes)   = placementBytes(2_000)
    val perCharacter              = (longBytes - shortBytes).toDouble / (longLength - shortLength)
    // A copy out of the rope comes to about 4.4 B a character, the string with the builder it grows in: one copy, not two.
    withClue(
      f"$shortBytes B at $shortLength characters, $longBytes B at $longLength: $perCharacter%.1f B a character: "
    )(
      perCharacter should be <= 6.0
    )
  }
