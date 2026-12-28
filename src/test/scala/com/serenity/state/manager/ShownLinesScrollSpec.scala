package com.serenity.state.manager

import java.util.concurrent.Executor

import scala.annotation.tailrec
import scala.collection.mutable

import com.serenity.config.AppConfig
import com.serenity.frontend.FrontendCapabilities
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How far a pane's first frame measures its document for the scrollbar when the rest is counted late (#2445): the
  * lines the frame draws, however many rows the screen has.
  */
class ShownLinesScrollSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewportSize = ViewportSize(100, 30)
  private val paneId       = PaneId(0)

  final private class ByHand extends Executor:
    private val queued                         = mutable.Queue.empty[Runnable]
    def pending: Int                           = queued.size
    override def execute(task: Runnable): Unit = queued.enqueue(task)

    @tailrec def runAll(): Unit =
      if queued.nonEmpty then
        queued.dequeue().run()
        runAll()

  private def stateOf(lines: Vector[String]): AppState =
    val buffer  = Buffer.fromString(BufferId(1), lines.mkString("\n"))
    val initial = AppState.initial(AppConfig.conventional)
    val state = initial.copy(
      runtime = initial.runtime.copy(viewportSize = Some(viewportSize)),
      persisted = initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = initial.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, buffer.id)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), paneId)))
        ),
        focus = Focus.EditorPane(paneId)
      )
    )
    LayoutEngine.syncViewportDimensions(state, viewportSize)

  final private case class LateScene(scene: AuthoritativeUiScene, wraps: WrappedLineCache.Bounded, executor: ByHand)

  private def lateScene(): LateScene =
    val wraps    = TestMeasure.wrapCache()
    val executor = new ByHand
    val scene = AuthoritativeUiScene(
      wrappedLines = wraps,
      scrollCounting = ScrollCounting.forFrontend(FrontendCapabilities.gui, executor, new ScrollCountNotice)
    )
    LateScene(scene, wraps, executor)

  private def linesDrawn(scene: UiSceneSnapshot): Set[Int] =
    scene.textSnapshots.get(paneId).fold(Set.empty[Int])(_.visualLines.map(_.bufferLine).toSet)

  private def paragraphs(count: Int, repeats: Int): Vector[String] =
    Vector.tabulate(count)(line => s"Paragraph $line " + "lorem ipsum dolor sit amet " * repeats)

  "A wrapped document taller than the screen" should "wrap no line past the last one its first frame draws" in {
    val late  = lateScene()
    val state = stateOf(paragraphs(count = 60, repeats = 12))

    val scene = late.scene.forState(state, viewportSize)
    val drawn = linesDrawn(scene)

    drawn.size should be < 30
    late.wraps.wrapStats.coldWraps + late.wraps.wrapStats.incrementalWraps should be <= drawn.size.toLong
  }

  it should "wait one late count for its bar even when it has fewer lines than the screen has rows" in {
    val late      = lateScene()
    val state     = stateOf(paragraphs(count = 20, repeats = 12))
    val firstSeen = late.scene.forState(state, viewportSize)

    linesDrawn(firstSeen).size should be < 20
    firstSeen.paneScrolls shouldBe empty
    late.executor.runAll()

    late.scene.forState(state, viewportSize).paneScrolls should contain key paneId
  }

  "A wrapped document the screen shows whole" should "be measured fully on its first frame, its bar there at once" in {
    val late  = lateScene()
    val state = stateOf(paragraphs(count = 5, repeats = 2))

    val scene = late.scene.forState(state, viewportSize)

    linesDrawn(scene) shouldBe (0 until 5).toSet
    scene.paneScrolls should contain key paneId
    late.executor.pending shouldBe 0
  }
