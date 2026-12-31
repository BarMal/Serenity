package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicInteger

import scala.collection.mutable
import scala.concurrent.duration.FiniteDuration

import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.layout.WrappedLineCache
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** While Go to Line is open, the page its number leads to is laid out ahead: one page at a time, the newest number's,
  * and only where Enter would do nothing but move the view.
  */
class JumpAheadSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  final private class ByHand extends Executor:
    private val queued                         = mutable.Queue.empty[Runnable]
    override def execute(task: Runnable): Unit = queued.enqueue(task)
    def pending: Int                           = queued.size
    def runNext(): Unit                        = queued.dequeue().run()

    @annotation.tailrec
    def runAll(): Unit =
      if queued.nonEmpty then
        runNext()
        runAll()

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

  private val bufferId = BufferId(1)

  private val writing: AppState =
    val buffer = Buffer.fromString(bufferId, (1 to 400).map(n => s"line $n").mkString("\n"))
    val layout = AppState.initial.persisted.layout
    val paneId = layout.activeEditorPaneId.getOrElse(PaneId(0))
    AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId)
        ),
        focus = Focus.EditorPane(paneId)
      )
    )

  private def asking(prompt: TextPrompt): AppState =
    ModalStateReducer.show(Modal.TextPrompt(prompt), writing).state

  private def goingTo(number: String): AppState = asking(TextPrompt.gotoLine(number))

  private def predicted(state: AppState): Option[AppState] = JumpAhead.predicted(state, WrappedLineCache.Uncached)

  "The state Go to Line leads to" should "have the prompt gone and the caret on the line asked for" in {
    val jumped = predicted(goingTo("290"))

    jumped.flatMap(_.persisted.buffers.get(bufferId)).map(_.editing.cursorPositions.map(_.line)) shouldBe Some(
      List(289)
    )
    jumped.map(_.persisted.focus) shouldBe Some(writing.persisted.focus)
    jumped.map(_.modalSurface) shouldBe Some(None)
  }

  it should "be none while there is no line to go to" in {
    predicted(goingTo("")) shouldBe None
    predicted(goingTo("0")) shouldBe None
    predicted(goingTo("99999999999")) shouldBe None
    predicted(writing) shouldBe None
  }

  it should "be none for a prompt whose answer does more than move the view" in {
    val site = RenameSite("file:///a.scala", LanguageId.Scala, 1, 1, CursorPosition(1, 1))
    val others = List(
      TextPrompt.sessionName(SessionNamePromptMode.SaveAs, "12"),
      TextPrompt.versionName(bufferId, "12"),
      TextPrompt.renameSymbol(site, "12")
    )
    others.map(prompt => predicted(asking(prompt))) shouldBe List(None, None, None)
  }

  it should "be none while the prompt is open but something else has focus" in {
    val open = goingTo("290")
    predicted(open.copy(persisted = open.persisted.copy(focus = writing.persisted.focus))) shouldBe None
  }

  private def laying() =
    val laidOut  = mutable.ListBuffer.empty[AppState]
    val executor = ByHand()
    val timer    = ByHandTimer()
    val ahead    = JumpAhead.oneAtATime((state, _) => laidOut += state, timer, executor)
    (ahead, laidOut, executor, timer)

  "Laying a jump out ahead" should "wait until the typing pauses" in {
    val (ahead, laidOut, executor, timer) = laying()
    val asked                             = goingTo("290")

    ahead.after(asked)
    executor.pending shouldBe 0
    timer.fireAll()
    executor.runAll()

    laidOut.toList shouldBe List(asked)
  }

  it should "lay out only the last of the numbers typed without a pause" in {
    val (ahead, laidOut, executor, timer) = laying()
    val numbers                           = List("2", "29", "290").map(goingTo)

    numbers.foreach(ahead.after)
    timer.fireAll()
    executor.runAll()

    laidOut.toList shouldBe List(numbers.last)
  }

  it should "have one page under way at most, and follow it with the newest number alone" in {
    val executor = ByHand()
    val timer    = ByHandTimer()
    val laidOut  = mutable.ListBuffer.empty[AppState]
    val later    = List("29", "290").map(goingTo)
    lazy val ahead: WrapAhead = JumpAhead.oneAtATime(
      (state, _) =>
        laidOut += state
        if laidOut.size == 1 then
          later.foreach { typed =>
            ahead.after(typed)
            timer.fireAll()
          }
          executor.pending shouldBe 0
      ,
      timer,
      executor
    )
    val first = goingTo("2")

    ahead.after(first)
    timer.fireAll()
    executor.runNext()
    executor.pending shouldBe 1
    executor.runAll()

    laidOut.toList shouldBe List(first, later.last)
  }

  it should "drop a page nobody has started once a newer state is committed, and call off one under way" in {
    val executor = ByHand()
    val timer    = ByHandTimer()
    val called   = mutable.ListBuffer.empty[Boolean]
    lazy val ahead: WrapAhead = JumpAhead.oneAtATime(
      (_, current) =>
        called += current()
        ahead.after(writing)
        called += current()
      ,
      timer,
      executor
    )

    ahead.after(goingTo("290"))
    timer.fireAll()
    ahead.after(writing)
    executor.runAll()
    called.toList shouldBe Nil

    ahead.after(goingTo("291"))
    timer.fireAll()
    executor.runAll()
    called.toList shouldBe List(true, false)
  }

  it should "go on to the next number after one that failed" in {
    val executor = ByHand()
    val timer    = ByHandTimer()
    val laidOut  = mutable.ListBuffer.empty[AppState]
    val failures = WrapAhead.PrepareFailures(_ => ())
    val broken   = goingTo("2")
    val ahead = JumpAhead.oneAtATime(
      (state, _) => if state eq broken then sys.error("broken") else laidOut += state,
      timer,
      executor,
      failures = failures
    )
    val next = goingTo("29")

    List(broken, next).foreach { typed =>
      ahead.after(typed)
      timer.fireAll()
      executor.runAll()
    }

    laidOut.toList shouldBe List(next)
    failures.count shouldBe 1L
  }

  it should "ask for nothing while no jump is being typed" in {
    val (ahead, laidOut, executor, timer) = laying()

    ahead.after(writing)
    timer.fireAll()
    executor.runAll()

    laidOut.toList shouldBe Nil
  }
