package com.serenity.state.manager

import java.nio.file.Path
import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicInteger

import scala.collection.mutable
import scala.concurrent.duration.FiniteDuration

import com.serenity.DockedPanelFixtures
import com.serenity.document.DocumentOutline
import com.serenity.keystroke.events.{Direction, ModalInputEvent, ModalNavigate}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.components.{ComponentResult, ModalComponent}
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.layout.{Location, PanelPosition, Symbol, WrappedLineCache}
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where the focused prompt, list or outline would go is laid out ahead: one page at a time, the newest, and only where
  * going there would do nothing but move the view.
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

  private val headed: AppState =
    val text = (1 to 30).map(n => s"# Chapter $n\n\n" + List.fill(12)("Some prose.").mkString("\n\n")).mkString("\n\n")
    val buffer = Buffer.fromString(bufferId, text)
    val read   = buffer.copy(document = buffer.document.copy(language = Some(LanguageId.Markdown)))
    writing.copy(persisted = writing.persisted.copy(buffers = Map(bufferId -> read)))

  private def shownBuffer(state: AppState): Buffer =
    state.persisted.buffers.getOrElse(bufferId, fail("the document is gone"))

  private def headings: List[Symbol] = DocumentOutline.forBuffer(shownBuffer(headed))

  private def headingAt(index: Int): Symbol = headings.lift(index).getOrElse(fail(s"no heading $index"))

  private def caretLine(state: AppState): Option[Int] =
    shownBuffer(state).editing.cursorPositions.headOption.map(_.line)

  private val panel = SurfaceId("outline")

  private def panelOf(content: List[Symbol] => SurfaceContent): AppState =
    val docked = DockedPanelFixtures.dock(headed, panel, content(headings), PanelPosition.Left, 30)
    docked.copy(persisted = docked.persisted.copy(focus = Focus.Surface(panel)))

  private def outlineAt(location: Location): AppState =
    panelOf(SurfaceContent.Outline(_, activeLocation = Some(location)))

  "The state an outline row leads to" should "have the caret on its heading and the document in focus" in {
    val target = headingAt(20)
    val jumped = predicted(outlineAt(target.location)).getOrElse(fail("nothing was predicted"))

    caretLine(jumped) shouldBe Some(target.location.line)
    jumped.persisted.focus shouldBe headed.persisted.focus
    jumped.runtime.navigation shouldBe headed.runtime.navigation
  }

  it should "be none for a row in another file, which has to be opened" in {
    predicted(outlineAt(headingAt(20).location.copy(path = Some(Path.of("/book/two.md"))))) shouldBe None
  }

  it should "be none for a panel that lists something else" in {
    val at = headingAt(20).location
    predicted(panelOf(SurfaceContent.Comments(_, Some(at)))) shouldBe None
  }

  private def picking(moves: Int, from: AppState = headed): AppState =
    val opened = HeadingPicker.withPickerOpened(from).getOrElse(fail("the picker did not open"))
    (1 to moves).foldLeft(opened)((state, _) => pickerKey(state, ModalNavigate(Direction.Down)))

  private def pickerKey(state: AppState, key: ModalInputEvent): AppState =
    ModalComponent(ModalType.ListPicker).processEvent(key, state) match
      case ComponentResult.ReducerUpdate(result) => result.state
      case other                                 => fail(s"the picker answered $other")

  private def withPicker(state: AppState)(change: ListPicker => ListPicker): AppState =
    state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.map { surface =>
      surface.content match
        case SurfaceContent.ModalWorkflow(Modal.ListPicker(picker)) =>
          surface.copy(content = SurfaceContent.ModalWorkflow(Modal.ListPicker(change(picker))))
        case _ => surface
    }))

  "The state Go to Heading leads to" should "have the list gone and the caret on the highlighted heading" in {
    val jumped = predicted(picking(20)).getOrElse(fail("nothing was predicted"))

    caretLine(jumped) shouldBe Some(headingAt(20).location.line)
    jumped.persisted.focus shouldBe headed.persisted.focus
    jumped.modalSurface shouldBe None
  }

  it should "not record where the caret came from, which only Enter does" in {
    predicted(picking(20)).map(_.runtime.navigation) shouldBe Some(headed.runtime.navigation)
  }

  it should "be none while the list is still searching, or its choice cannot be taken" in {
    predicted(withPicker(picking(20))(_.copy(searchPending = true))) shouldBe None
    predicted(withPicker(picking(20))(picker => picker.copy(pending = picker.selectedChoice))) shouldBe None
  }

  it should "be none for a heading in a document this pane does not show" in {
    val other = Buffer.fromString(BufferId(2), "elsewhere")
    val both  = picking(20)
    val swapped = both.copy(persisted =
      both.persisted.copy(
        buffers = both.persisted.buffers + (other.id -> other),
        layout = both.persisted.layout.copy(editorPanes =
          both.persisted.layout.editorPanes.map((id, _) => id -> EditorPane.withBuffer(id, other.id))
        )
      )
    )
    predicted(swapped) shouldBe None
  }

  it should "be none for any other list, though its choice goes to a line of the same document" in {
    predicted(withPicker(picking(20))(_.copy(title = "Find in open documents"))) shouldBe None
  }

  private def finding(query: String, results: Vector[FindResult], at: Int = 0): AppState =
    ModalStateReducer.show(Modal.Find(TextField.of(query), results, at), headed).state

  private lazy val found = headings.map(heading => FindResult(heading.location.line, 2)).toVector

  "The state the next match leads to" should "have the caret on it and the find box still open" in {
    val jumped = predicted(finding("Chapter", found)).getOrElse(fail("nothing was predicted"))

    caretLine(jumped) shouldBe Some(headingAt(0).location.line)
    predicted(jumped).flatMap(caretLine) shouldBe Some(headingAt(1).location.line)
    jumped.modalSurface.map(_.id) shouldBe finding("Chapter", found).modalSurface.map(_.id)
    jumped.runtime.navigation shouldBe headed.runtime.navigation
  }

  it should "be none with nothing found" in {
    predicted(finding("Chapter", Vector.empty)) shouldBe None
    predicted(finding("", Vector.empty)) shouldBe None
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

  it should "lay out where the highlight rests, not the rows it passed" in {
    val (ahead, laidOut, executor, timer) = laying()
    val passed                            = List(5, 6, 7).map(picking(_))

    passed.foreach(ahead.after)
    timer.fireAll()
    executor.runAll()

    laidOut.toList shouldBe List(passed.last)
  }

  it should "ask for nothing while no jump is in hand" in {
    val (ahead, laidOut, executor, timer) = laying()

    ahead.after(writing)
    timer.fireAll()
    executor.runAll()

    laidOut.toList shouldBe Nil
  }
