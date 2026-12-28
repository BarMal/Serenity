package com.serenity.state.manager

import com.serenity.config.MarkdownViewMode
import com.serenity.keystroke.events.{DeleteBackward, Event, InsertChar, MoveDown, MoveLeft, MoveRight, MoveUp, NewLine}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.components.{ComponentResult, EditorPaneComponent}
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{ViewportSize, WorkspaceNode, WorkspaceNodeId, WorkspaceTree, WrappedLineCache}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** The placement the input path makes with its [[PlacementMemo]] is the placement it would make without one: every key
  * the memo lets skip re-measuring the pane must leave the view exactly where measuring it would.
  */
class CursorPlacementShortcutSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private val vocabulary =
    Vector(
      "lorem",
      "ipsum",
      "dolor",
      "sit",
      "amet",
      "consectetur",
      "adipiscing",
      "elit",
      "sed",
      "do",
      "eiusmod",
      "tempor",
      "incididunt",
      "labore",
      "magna",
      "aliqua",
      "veniam",
      "quis",
      "nostrud",
      "exercitation",
      "a",
      "I"
    )

  private def stateWith(
    text: String,
    cursors: List[CursorPosition],
    columns: Int,
    lines: Int,
    markdown: Option[MarkdownViewMode] = None
  ): AppState =
    val plain = Buffer.fromString(bufferId, text)
    val document =
      markdown.fold(plain.document)(_ => plain.document.copy(language = Some(LanguageId.Markdown)))
    val buffer = plain.copy(
      document = document,
      viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = columns, visibleLines = lines),
      editing = EditingState(cursors)
    )
    val base    = AppState.initial
    val surface = base.persisted.config.surfaceConfig.copy(wordWrapEnabled = true, typewriterScrollingEnabled = false)
    val config  = base.persisted.config.withSurfaceConfig(surface)
    base.copy(
      persisted = base.persisted.copy(
        config = markdown.fold(config)(config.withMarkdownViewMode),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = base.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime
        .copy(viewportSize = Some(ViewportSize(columns + 10, lines + 6)), anchorWraps = TestMeasure.anchorWraps())
    )

  private def buffer(state: AppState): Buffer = state.persisted.buffers(bufferId)

  private def withViewport(state: AppState, viewport: Viewport): AppState =
    state.copy(persisted =
      state.persisted.copy(buffers = state.persisted.buffers + (bufferId -> buffer(state).copy(viewport = viewport)))
    )

  private def withCursors(state: AppState, cursors: List[CursorPosition]): AppState =
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers + (bufferId -> buffer(state).copy(editing = EditingState(cursors)))
      )
    )

  /** Places `state` without the memo and with it, checks the two agree, and hands back the state carrying that
    * placement and whether the memo answered it.
    */
  private def placedBothWays(state: AppState, cache: WrappedLineCache, memo: PlacementMemo): (AppState, Boolean) =
    val b      = buffer(state)
    val cursor = b.editing.cursorPositions.head
    val full   = CursorViewport.adjustForCursor(b, state, cursor, cache)
    val before = memo.shortcutsTaken
    val fast   = CursorViewport.adjustForCursor(b, state, cursor, cache, placements = Some(memo))
    withClue(s"cursor $cursor, viewport ${b.viewport}: ")(fast shouldBe full)
    (withViewport(state, full), memo.shortcutsTaken > before)

  private def applied(cache: WrappedLineCache)(state: AppState, event: Event): AppState =
    new EditorPaneComponent(paneId, cache).processEvent(event, state) match
      case ComponentResult.ReducerUpdate(update) => update.state
      case ComponentResult.StateChange(update)   => update(state)
      case _                                     => state

  private enum Op:
    case Type(char: Char)
    case Key(event: Event)
    case TypeOnTwoLines(char: Char)
    case HashAtLineStart

  private def run(cache: WrappedLineCache)(state: AppState, op: Op): AppState =
    op match
      case Op.Type(char) => applied(cache)(state, InsertChar(char))
      case Op.Key(event) => applied(cache)(state, event)
      case Op.TypeOnTwoLines(char) =>
        val head  = buffer(state).editing.cursorPositions.head
        val other = buffer(state).document.content.lineCount - 1 - head.line
        val lines = Option.when(other != head.line && other >= 0)(CursorPosition(other, 0)).toList
        applied(cache)(withCursors(state, head :: lines), InsertChar(char))
      case Op.HashAtLineStart =>
        val head = buffer(state).editing.cursorPositions.head
        applied(cache)(withCursors(state, List(CursorPosition(head.line, 0))), InsertChar('#'))

  /** Runs `ops` from `start`, placing both ways after each, and counts the keys the memo answered. */
  private def typed(start: AppState, ops: List[Op]): Int =
    val cache        = TestMeasure.wrapCache()
    val memo         = PlacementMemo()
    val (settled, _) = placedBothWays(start, cache, memo)
    ops
      .foldLeft((settled, 0)) {
        case ((state, taken), op) =>
          val (placed, answered) = placedBothWays(run(cache)(state, op), cache, memo)
          (placed, taken + (if answered then 1 else 0))
      }
      ._2

  private val paragraph: Gen[String] =
    Gen.choose(1, 80).flatMap(words => Gen.listOfN(words, Gen.oneOf(vocabulary)).map(_.mkString(" ")))

  private val line: Gen[String] =
    Gen.frequency(
      1 -> Gen.const(""),
      2 -> Gen.choose(1, 5).flatMap(n => Gen.listOfN(n, Gen.oneOf(vocabulary)).map(_.mkString(" "))),
      6 -> paragraph,
      1 -> paragraph.map(text => s"# ${text.take(30)}")
    )

  private val op: Gen[Op] =
    Gen.frequency(
      50 -> Gen.alphaLowerChar.map(Op.Type(_)),
      15 -> Gen.const(Op.Type(' ')),
      8  -> Gen.const(Op.Key(DeleteBackward)),
      4  -> Gen.const(Op.Key(MoveLeft)),
      4  -> Gen.const(Op.Key(MoveRight)),
      3  -> Gen.const(Op.Key(MoveUp)),
      3  -> Gen.const(Op.Key(MoveDown)),
      4  -> Gen.const(Op.Key(NewLine)),
      4  -> Gen.alphaLowerChar.map(Op.TypeOnTwoLines(_)),
      3  -> Gen.const(Op.HashAtLineStart)
    )

  final private case class Scenario(
      lines: List[String],
      columns: Int,
      paneLines: Int,
      markdown: Option[MarkdownViewMode],
      cursorLine: Int,
      cursorColumnShare: Double,
      topShare: Double,
      ops: List[Op]
  ):

    def start: AppState =
      val text   = lines.mkString("\n")
      val row    = cursorLine.min(lines.length - 1)
      val column = (lines(row).length * cursorColumnShare).toInt
      val state  = stateWith(text, List(CursorPosition(row, column)), columns, paneLines, markdown)
      // A top anywhere from the caret's own line to a pane above it: the caret starts mid-pane, at its bottom edge or
      // below it, as a wheel or an earlier jump left it.
      val top = (row - (topShare * (paneLines + 4)).toInt).max(0)
      withViewport(state, buffer(state).viewport.copy(topLine = top, topVisualLine = 0))

  private val scenario: Gen[Scenario] =
    for
      count     <- Gen.choose(2, 60)
      lines     <- Gen.listOfN(count, line)
      columns   <- Gen.choose(24, 100)
      paneLines <- Gen.choose(6, 30)
      markdown <- Gen.frequency(
        6 -> Gen.const(None),
        1 -> Gen.const(Some(MarkdownViewMode.Source)),
        1 -> Gen.const(Some(MarkdownViewMode.LivePreview)),
        1 -> Gen.const(Some(MarkdownViewMode.Read))
      )
      cursorLine  <- Gen.choose(0, count - 1)
      columnShare <- Gen.choose(0.0, 1.0)
      topShare    <- Gen.choose(0.0, 1.0)
      opCount     <- Gen.choose(1, 30)
      ops         <- Gen.listOfN(opCount, op)
    yield Scenario(lines, columns, paneLines, markdown, cursorLine, columnShare, topShare, ops)

  "Placing a viewport with the input path's memo" should "leave every view where measuring the pane would" in
    forAll(scenario, minSuccessful(150)) { generated =>
      val _ = typed(generated.start, generated.ops)
    }

  private val prose: List[String] =
    List.tabulate(40)(index =>
      List.tabulate(12 + index % 7 * 9)(word => vocabulary(word * 7 % vocabulary.size)).mkString(" ")
    )

  private def letters(count: Int): List[Op] =
    List.tabulate(count)(index => if index % 6 == 5 then Op.Type(' ') else Op.Type(('a' + index % 26).toChar))

  it should "agree when typing changes how many rows the caret's line wraps to" in {
    val start = stateWith(prose.mkString("\n"), List(CursorPosition(20, prose(20).length)), 40, 20)
    val _     = typed(withViewport(start, buffer(start).viewport.copy(topLine = 14)), letters(120))
  }

  it should "agree when a soft wrap moves the caret to the next row of its line" in {
    val start = stateWith(prose.mkString("\n"), List(CursorPosition(20, 30)), 40, 20)
    typed(withViewport(start, buffer(start).viewport.copy(topLine = 14)), letters(60)) should be > 0
  }

  it should "agree with the caret on the pane's bottom edge" in {
    val start = stateWith(prose.mkString("\n"), List(CursorPosition(20, 10)), 60, 12)
    val _     = typed(withViewport(start, buffer(start).viewport.copy(topLine = 9)), letters(40))
  }

  it should "agree with several carets, and leave a key that edits two lines to the full placement" in {
    val start = stateWith(prose.mkString("\n"), List(CursorPosition(20, 10)), 60, 20)
    typed(
      withViewport(start, buffer(start).viewport.copy(topLine = 14)),
      List.fill(20)(Op.TypeOnTwoLines('x'))
    ) shouldBe 0
  }

  it should "leave Markdown's live and read views, whose rows hang on other lines, to the full placement" in {
    for mode <- List(MarkdownViewMode.LivePreview, MarkdownViewMode.Read) do
      val start = stateWith(prose.mkString("\n"), List(CursorPosition(20, 10)), 60, 20, Some(mode))
      withClue(s"$mode: ")(
        typed(withViewport(start, buffer(start).viewport.copy(topLine = 14)), letters(40)) shouldBe 0
      )
  }

  it should "answer most keys of plain typing mid-pane itself" in {
    val start = stateWith(prose.mkString("\n"), List(CursorPosition(20, 30)), 80, 24)
    val keys  = 200
    val taken = typed(withViewport(start, buffer(start).viewport.copy(topLine = 12)), letters(keys))
    taken.toDouble / keys should be >= 0.8
  }

end CursorPlacementShortcutSpec
