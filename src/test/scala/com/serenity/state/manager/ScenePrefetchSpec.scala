package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicInteger

import scala.collection.mutable
import scala.concurrent.duration.FiniteDuration

import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.{Layout, WorkspaceNode, WorkspaceNodeId, WorkspaceTree, WrappedLineCache}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The scene a PageDown would show is laid out ahead once commits go quiet, and at once after a page move so a held
  * key's next page starts as soon as this one is committed; a newer commit replaces a pending one.
  */
class ScenePrefetchSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  final private class ByHand extends Executor:
    private val queued                         = mutable.Queue.empty[Runnable]
    override def execute(task: Runnable): Unit = queued.enqueue(task)

    @annotation.tailrec
    def runAll(): Unit =
      if queued.nonEmpty then
        queued.dequeue().run()
        runAll()

    def pending: Int = queued.size

  final private class ByHandTimer extends QuietTimer:
    private val due = mutable.LinkedHashMap.empty[Int, Runnable]
    private val ids = AtomicInteger(0)

    def after(delay: FiniteDuration)(task: Runnable): () => Unit =
      val id = ids.getAndIncrement()
      due(id) = task
      () =>
        val _ = due.remove(id)

    def fireAll(): Unit =
      val tasks = due.values.toList
      due.clear()
      tasks.foreach(_.run())

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private def showing(topLine: Int, visibleLines: Int = 20): AppState =
    val buffer = Buffer.fromString(bufferId, (1 to 400).map(n => s"line $n").mkString("\n"))
    val shown  = buffer.copy(viewport = buffer.viewport.copy(topLine = topLine, visibleLines = visibleLines))
    AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(
        buffers = Map(bufferId -> shown),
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

  private def prefetcher() =
    val prepared = mutable.ListBuffer.empty[AppState]
    val executor = ByHand()
    val timer    = ByHandTimer()
    (ScenePrefetch.scheduled(state => prepared += state, timer, executor), prepared, executor, timer)

  "A scene prefetch" should "lay out ahead once commits have gone quiet" in {
    val (prefetch, prepared, executor, timer) = prefetcher()
    val typed                                 = showing(0)

    prefetch.after(typed)
    executor.pending shouldBe 0
    timer.fireAll()
    executor.runAll()

    prepared.toList shouldBe List(typed)
  }

  it should "lay out ahead at once after a page move, without waiting for quiet" in {
    val (prefetch, prepared, executor, _) = prefetcher()
    prefetch.after(showing(0))
    val paged = showing(20)

    prefetch.after(paged)
    executor.runAll()

    prepared.toList shouldBe List(paged)
  }

  it should "not lay out ahead for a commit a newer one replaced" in {
    val (prefetch, prepared, executor, timer) = prefetcher()
    val first                                 = showing(0)
    val newer                                 = showing(1)

    prefetch.after(first)
    prefetch.after(newer)
    timer.fireAll()
    executor.runAll()

    prepared.toList shouldBe List(newer)
  }

  private def warming() =
    val laidOut  = mutable.ListBuffer.empty[AppState]
    val warmed   = mutable.ListBuffer.empty[AppState]
    val executor = ByHand()
    val timer    = ByHandTimer()
    val prefetch = ScenePrefetch.thenWarming(
      state =>
        laidOut += state
        Some(state)
      ,
      (state, _) => warmed += state,
      timer,
      executor
    )
    (prefetch, laidOut, warmed, executor, timer)

  "Work on a page laid out ahead" should "wait for quiet after a page move, so it never competes with that page's frame" in {
    val (prefetch, laidOut, warmed, executor, timer) = warming()
    prefetch.after(showing(0))
    val paged = showing(20)

    prefetch.after(paged)
    executor.runAll()
    laidOut.toList shouldBe List(paged)
    warmed.toList shouldBe Nil

    timer.fireAll()
    executor.runAll()
    warmed.toList shouldBe List(paged)
  }

  it should "never start while a key is held and each page replaces the last" in {
    val (prefetch, _, warmed, executor, timer) = warming()
    val pages                                  = List(0, 20, 40, 60).map(showing(_))

    pages.foreach { page =>
      prefetch.after(page)
      executor.runAll()
    }
    warmed.toList shouldBe Nil

    timer.fireAll()
    executor.runAll()
    warmed.toList shouldBe List(pages.last)
  }

  it should "start once the page is on screen, before any quiet, and only once" in {
    val (prefetch, laidOut, warmed, executor, timer) = warming()
    prefetch.after(showing(0))
    val paged = showing(20)
    prefetch.after(paged)
    executor.runAll()

    prefetch.onceShown(paged).foreach(_())
    executor.runAll()
    warmed.toList shouldBe List(paged)

    timer.fireAll()
    executor.runAll()
    laidOut.toList shouldBe List(paged, paged)
    warmed.toList shouldBe List(paged)
  }

  it should "not start for a page a newer commit replaced before it was on screen" in {
    val (prefetch, _, warmed, executor, _) = warming()
    prefetch.after(showing(0))
    val paged = showing(20)
    prefetch.after(paged)
    val work = prefetch.onceShown(paged)
    prefetch.after(showing(40))

    work should not be empty
    work.foreach(_())
    executor.runAll()
    warmed.toList shouldBe Nil
  }

  it should "leave a commit that moved no page to the wait for quiet" in {
    val (prefetch, _, _, _, _) = warming()
    prefetch.after(showing(0))
    val stepped = showing(1)
    prefetch.after(stepped)

    prefetch.onceShown(stepped) shouldBe None
  }

  it should "use the page already laid out for that state rather than laying it out twice" in {
    val (prefetch, laidOut, warmed, executor, timer) = warming()
    val typed                                        = showing(0)

    prefetch.after(typed)
    timer.fireAll()
    executor.runAll()

    laidOut.toList shouldBe List(typed)
    warmed.toList shouldBe List(typed)
  }

  "The state a PageDown predicts" should "show the focused pane a page further on" in {
    val state     = showing(0)
    val predicted = ScenePrefetch.predictedPageDown(state, WrappedLineCache.Uncached)

    predicted.flatMap(_.persisted.buffers.get(bufferId)).map(_.viewport.topLine).getOrElse(0) should be > 0
  }

  it should "be none when no editor pane has focus" in {
    val unfocused = showing(0).copy(persisted = showing(0).persisted.copy(focus = Focus.EditorPane(PaneId(9))))

    ScenePrefetch.predictedPageDown(unfocused, WrappedLineCache.Uncached) shouldBe None
  }
