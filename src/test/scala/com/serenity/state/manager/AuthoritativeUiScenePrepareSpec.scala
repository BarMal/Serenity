package com.serenity.state.manager

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{CountDownLatch, Executor, Executors, TimeUnit}

import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}

import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestFontSpecs
import com.serenity.ui.layout.{Layout, ViewportSize, WorkspaceNode, WorkspaceNodeId, WorkspaceTree}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A scene laid out ahead, off the frame, for a state the next frame may show: found by that frame under the scene's
  * own key, and otherwise without effect on what any frame shows or on the scroll counting a frame drives.
  */
class AuthoritativeUiScenePrepareSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll:

  given Balance = Balance.default

  private val workers    = Executors.newFixedThreadPool(2)
  given ExecutionContext = ExecutionContext.fromExecutor(workers)

  override protected def afterAll(): Unit =
    workers.shutdownNow()
    ()

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)
  private val viewport = ViewportSize(80, 24)
  private val code     = TestFontSpecs.logical("Monospaced", 12f)
  private val prose    = TestFontSpecs.logical("Serif", 12f)

  private def stateWith(text: String): AppState =
    val buffer = Buffer.fromString(bufferId, text)
    AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), paneId)))
        ),
        focus = Focus.EditorPane(paneId),
        config = AppConfig.default
      )
    )

  private def scrolledTo(state: AppState, topLine: Int): AppState =
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updatedWith(bufferId)(_.map(b => b.copy(viewport = b.viewport.copy(topLine = topLine))))
      )
    )

  final private class CountedBuilds(gate: Option[AppState] = None, counting: ScrollCounting = ScrollCounting.Inline):
    val builds  = AtomicInteger(0)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)

    val scene: AuthoritativeUiScene =
      AuthoritativeUiScene(
        wrappedLines = com.serenity.testkit.TestMeasure.wrapCache(),
        decorateBuild = real =>
          (state, size, codeFont, textFont, metrics) =>
            builds.incrementAndGet()
            if gate.exists(_ eq state) then
              entered.countDown()
              release.await()
            real(state, size, codeFont, textFont, metrics)
        ,
        scrollCounting = counting
      )

  // Wrapped prose longer than the screen: a frame showing it leaves its rows to be counted after it.
  private def wrappingProse(topLine: Int): AppState =
    val text     = Vector.tabulate(300)(n => s"Paragraph $n " + "lorem ipsum dolor sit amet " * 12).mkString("\n")
    val buffer   = Buffer.fromString(bufferId, text)
    val scrolled = buffer.copy(viewport = buffer.viewport.scrolledTo(topLine, 0, 0))
    val initial  = AppState.initial(AppConfig.conventional)
    val state = initial.copy(
      runtime = initial.runtime.copy(viewportSize = Some(viewport)),
      persisted = initial.persisted.copy(
        buffers = Map(buffer.id -> scrolled),
        bufferOrder = List(buffer.id),
        layout = initial.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, buffer.id)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), paneId)))
        ),
        focus = Focus.EditorPane(paneId),
        config = AppConfig.conventional
      )
    )
    com.serenity.ui.layout.LayoutEngine.syncViewportDimensions(state, viewport)

  private val page     = stateWith((1 to 400).map(n => s"line $n").mkString("\n"))
  private val nextPage = scrolledTo(page, 30)

  "A scene laid out ahead" should "be the one the next frame showing that state is handed" in {
    val counted = CountedBuilds()
    counted.scene.forState(page, viewport, code, prose)

    counted.scene.prepareAhead(nextPage)
    val built = counted.builds.get()
    counted.scene.forState(nextPage, viewport, code, prose)

    built shouldBe 2
    counted.builds.get() shouldBe 2
  }

  it should "be handed back with what it was laid out for, whether laid out now or found published" in {
    val counted = CountedBuilds()
    counted.scene.forState(page, viewport, code, prose)

    val laidOut = counted.scene.prepareAhead(nextPage)
    val found   = counted.scene.prepareAhead(nextPage)
    val shown   = counted.scene.forState(nextPage, viewport, code, prose)

    laidOut shouldBe Some(SceneAhead(nextPage, shown, viewport, code, prose))
    found shouldBe laidOut
  }

  it should "not be laid out before any frame has been drawn" in {
    val counted = CountedBuilds()

    counted.scene.prepareAhead(nextPage) shouldBe None

    counted.builds.get() shouldBe 0
  }

  it should "be laid out for the frame's fonts, never for hit-testing's" in {
    val counted = CountedBuilds()
    counted.scene.forState(page, viewport)

    counted.scene.prepareAhead(nextPage)

    counted.builds.get() shouldBe 1
  }

  it should "hand the scroll counting nothing, as no frame showed it" in {
    val handedOff = AtomicInteger(0)
    val byHand: Executor = _ =>
      val _ = handedOff.incrementAndGet()
    val counted = CountedBuilds(counting = ScrollCounting.deferred(byHand, _ => ()))
    counted.scene.forState(wrappingProse(0), viewport, code, prose)
    val byFrame = handedOff.get()

    counted.scene.prepareAhead(wrappingProse(40))

    byFrame should be > 0
    handedOff.get() shouldBe byFrame
  }

  it should "be laid out once when a frame asks for the same state while it is being laid out" in {
    val counted = CountedBuilds(gate = Some(nextPage))
    counted.scene.forState(page, viewport, code, prose)

    val ahead = Future(counted.scene.prepareAhead(nextPage))
    counted.entered.await(10, TimeUnit.SECONDS) shouldBe true
    val frame = Future(counted.scene.forState(nextPage, viewport, code, prose))
    counted.release.countDown()
    Await.result(ahead, 10.seconds)
    val shown = Await.result(frame, 10.seconds)

    counted.builds.get() shouldBe 2
    counted.scene.forState(nextPage, viewport, code, prose) should be theSameInstanceAs shown
  }
