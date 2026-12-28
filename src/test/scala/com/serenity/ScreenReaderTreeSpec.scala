package com.serenity

import java.nio.charset.StandardCharsets

import com.serenity.config.AppConfig
import com.serenity.richtext.InlineAtom
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.accessibility.tree.*
import com.serenity.ui.accessibility.{AccessibilityRole, AccessibilitySnapshot, AccessibleNode, AccessibleValue}
import com.serenity.ui.layout.{FrameGeometry, Layout, LayoutRect, PixelRect, TextGeometry, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The accessibility snapshot as the tree a native screen-reader library takes: numbered nodes, text cut into runs, and
  * after the first update only what changed.
  */
class ScreenReaderTreeSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val monoFont    = TestFontSpecs.logical("Monospaced", 12f)
  private val cellMetrics = TestMeasure.cellMetrics(monoFont)
  private val viewport    = ViewportSize(60, 12)
  private val paneId      = PaneId(0)
  private val bufferId    = BufferId(1)

  private def stateShowing(content: Rope, cursor: Cursor = Cursor(CursorPosition(0, 0))): AppState =
    val buffer = Buffer(bufferId, Document(content)).copy(editing = EditingState.fromCursors(List(cursor)))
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
        focus = Focus.EditorPane(paneId),
        config = AppConfig.default.withoutStatusLine.withLineNumbers(false).withWordWrap(true)
      )
    )

  private def geometryOf(state: AppState): FrameGeometry =
    val scene = TestMeasure.renderCaches().authoritativeScene.forState(state, viewport, monoFont, monoFont)
    FrameGeometry.of(state, scene, cellMetrics, measuresText = false)

  private def step(tree: ScreenReaderTree, state: AppState): ScreenReaderTree.Step =
    tree.next(AccessibilitySnapshot.from(state, viewport), geometryOf(state))

  private def first(state: AppState): ScreenReaderTree.Step = step(ScreenReaderTree.empty, state)

  private def nodesOf(update: TreeUpdate): Map[TreeNodeId, TreeNode] = update.nodes.toMap

  private def documentIn(update: TreeUpdate): TreeNode =
    update.nodes.map(_._2).find(_.role == TreeRole.Document).getOrElse(fail("no document"))

  private def runsIn(update: TreeUpdate): Vector[(TreeNodeId, TextRun)] =
    val nodes = nodesOf(update)
    documentIn(update).children.map(id => id -> nodes.get(id).flatMap(_.run).getOrElse(fail(s"$id is not a run")))

  private def textOf(update: TreeUpdate): String = runsIn(update).map(_._2.text).mkString

  /** Where a stop is, as an offset into the text the screen reader has. */
  private def offsetIn(update: TreeUpdate, stop: TextStop): Int =
    val runs   = runsIn(update)
    val before = runs.takeWhile(_._1 != stop.run).map(_._2.text.length).sum
    val run    = runs.collectFirst { case (stop.run, found) => found }.getOrElse(fail("stop outside the document"))
    val bytes  = run.characterLengths.take(stop.character).sum
    before + String(run.text.getBytes(StandardCharsets.UTF_8).take(bytes), StandardCharsets.UTF_8).length

  private def focusOffset(update: TreeUpdate): Int =
    documentIn(update).selection.map(selection => offsetIn(update, selection.focus)).getOrElse(fail("no caret"))

  private val pane = LayoutRect(0, 0, 60, 12)

  private def snapshotOf(nodes: AccessibleNode*): AccessibilitySnapshot = AccessibilitySnapshot(nodes.toList, Nil)

  private def control(
    id: String,
    role: AccessibilityRole,
    name: String,
    value: Option[String] = None,
    selected: Boolean = false,
    focused: Boolean = false
  ): AccessibleNode =
    AccessibleNode(id, role, name, AccessibleValue.plain(value), selected, focused, LayoutRect(2, 1, 10, 1))

  private def showing(tree: ScreenReaderTree, snapshot: AccessibilitySnapshot): ScreenReaderTree.Step =
    tree.next(snapshot, geometryOf(stateShowing(Rope(""))))

  private def richText(raw: String, caret: Int): AccessibilitySnapshot =
    val value = AccessibleValue.DocumentText(Rope(raw), true, AccessibleValue.TextSelection(caret, caret), Some(paneId))
    snapshotOf(AccessibleNode("pane:0", AccessibilityRole.Document, "letter", Some(value), false, true, pane))

  "The first update" should "hold every node under one window, with the document focused" in {
    val update = first(stateShowing(Rope("alpha\nbeta"))).update
    val nodes  = nodesOf(update)
    val window = nodes(ScreenReaderTree.WindowId)

    window.role shouldBe TreeRole.Window
    nodes(update.focus).role shouldBe TreeRole.Document
    nodes(update.focus).name shouldBe "Untitled document"
    window.children should contain(update.focus)
    nodes.values.flatMap(_.children).toList.sorted shouldBe (nodes.keySet - ScreenReaderTree.WindowId).toList.sorted
  }

  it should "give a control its name, value, selection and place in pixels" in {
    val update = showing(
      ScreenReaderTree.empty,
      snapshotOf(
        control("surface:a/x", AccessibilityRole.Button, "Open", Some("Ctrl+O"), selected = true, focused = true)
      )
    ).update
    val button = nodesOf(update)(update.focus)

    button.role shouldBe TreeRole.Button
    button.name shouldBe "Open"
    button.value shouldBe Some("Ctrl+O")
    button.selected shouldBe true
    button.bounds shouldBe Some(
      PixelRect(2 * cellMetrics.charWidth, cellMetrics.lineHeight, 10 * cellMetrics.charWidth, cellMetrics.lineHeight)
    )
  }

  it should "put a surface's controls inside it" in {
    val update = showing(
      ScreenReaderTree.empty,
      snapshotOf(
        control("surface:a", AccessibilityRole.Dialog, "Open file"),
        control("surface:a/item:/tmp/x", AccessibilityRole.Button, "x"),
        control("surface:gone/y", AccessibilityRole.Button, "y")
      )
    ).update
    val nodes = nodesOf(update)
    val named = nodes.map((id, node) => node.name -> id)

    nodes(named("Open file")).children shouldBe Vector(named("x"))
    nodes(ScreenReaderTree.WindowId).children shouldBe Vector(named("Open file"), named("y"))
  }

  it should "keep two nodes apart when they share an id" in {
    val update = showing(
      ScreenReaderTree.empty,
      snapshotOf(
        control("surface:a/heading", AccessibilityRole.Heading, "One"),
        control("surface:a/heading", AccessibilityRole.Heading, "Two")
      )
    ).update

    nodesOf(update)(ScreenReaderTree.WindowId).children.distinct should have size 2
    update.nodes.map(_._2.name) should contain allOf ("One", "Two")
  }

  it should "name a status by its message, which is what a live region speaks" in {
    val update =
      showing(
        ScreenReaderTree.empty,
        snapshotOf(control("s/status", AccessibilityRole.Status, "Status", Some("Saved")))
      ).update
    val status = update.nodes.map(_._2).find(_.role == TreeRole.Status)

    status.map(_.name) shouldBe Some("Saved")
    status.flatMap(_.value) shouldBe None
  }

  it should "focus the window when nothing in it has the focus" in {
    val step = showing(ScreenReaderTree.empty, snapshotOf(control("a", AccessibilityRole.Button, "A")))
    step.update.focus shouldBe ScreenReaderTree.WindowId
  }

  "A document's text" should "be cut into one run a line, each ending in its line break" in {
    val runs = runsIn(first(stateShowing(Rope("alpha\n\nbeta\n"))).update).map(_._2)

    runs.map(_.text) shouldBe Vector("alpha\n", "\n", "beta\n", "")
    runs.map(_.characterLengths) shouldBe Vector(Vector.fill(6)(1), Vector(1), Vector.fill(5)(1), Vector.empty)
  }

  it should "still have a run to hold the caret when it is empty" in {
    val update = first(stateShowing(Rope(""))).update

    runsIn(update).map(_._2.text) shouldBe Vector("")
    documentIn(update).selection.map(_.focus) shouldBe Some(TextStop(runsIn(update)(0)._1, 0))
  }

  it should "count what the editor steps over as one character, in UTF-8 bytes" in {
    val runs = runsIn(first(stateShowing(Rope("ae\u0301\uD83D\uDC69\u200D\uD83D\uDCBB\nz"))).update).map(_._2)

    runs.map(_.characterLengths) shouldBe Vector(Vector(1, 3, 11, 1), Vector(1))
  }

  it should "split a cluster whose bytes would not fit the length the library stores" in {
    val run = runsIn(first(stateShowing(Rope("a" + "\u0301" * 300))).update).map(_._2)

    run.flatMap(_.characterLengths).max should be <= 255
    run.flatMap(_.characterLengths).sum shouldBe 601
  }

  it should "start words where the editor's word motion stops" in {
    val run = runsIn(first(stateShowing(Rope("  foo bar.baz"))).update)(0)._2

    run.wordStarts shouldBe Vector(0, 2, 6, 9, 10)
  }

  it should "cut a painted line at its wraps, and place each character on its row" in {
    val state  = stateShowing(Rope("word " * 20 + "\nnext"))
    val rows   = geometryOf(state)
    val seen   = TextGeometry.visibleRows(rows.scene, paneId, cellMetrics, measuresText = false)
    val update = first(state).update
    val nodes  = nodesOf(update)
    val runs   = documentIn(update).children.map(nodes)

    seen.count(_.bufferLine == 0) should be > 1
    runs should have size seen.size
    runs.flatMap(_.bounds) shouldBe seen.map(_.rect)
    val spans  = runs(0).run.flatMap(_.spans).getOrElse(fail("the first row is painted"))
    val carets = seen.head.caretXsPx
    spans.positionsPx shouldBe carets.init.map(_ - carets.head)
    spans.widthsPx shouldBe carets.init.zip(carets.tail).map((left, right) => right - left)
    runs.flatMap(_.run).foreach { run =>
      run.nextOnLine shouldBe None
      run.previousOnLine shouldBe None
      run.spans.foreach(_.positionsPx should have size run.characterLengths.size)
    }
  }

  it should "leave text scrolled out of sight without a place" in {
    val update = first(stateShowing(Rope((0 until 40).map(n => s"line $n").mkString("\n")))).update
    val nodes  = nodesOf(update)
    val runs   = documentIn(update).children.map(nodes)

    runs should have size 40
    runs.head.bounds should not be empty
    runs.last.bounds shouldBe None
    runs.last.run.flatMap(_.spans) shouldBe None
  }

  it should "chain the pieces of a line too long for one run" in {
    val offScreen = "\n" * 30
    val runs      = runsIn(first(stateShowing(Rope(offScreen + "x" * 600))).update).drop(30)

    runs.map(_._2.characterLengths.size) shouldBe Vector(256, 256, 88)
    runs.map(_._2.nextOnLine) shouldBe Vector(Some(runs(1)._1), Some(runs(2)._1), None)
    runs.map(_._2.previousOnLine) shouldBe Vector(None, Some(runs(0)._1), Some(runs(1)._1))
  }

  it should "read a rich document's placeholders as the text they stand for" in {
    val raw    = s"one${InlineAtom.SoftBreakCharacter}t${InlineAtom.OpaqueCharacter}wo"
    val update = showing(ScreenReaderTree.empty, richText(raw, caret = 6)).update

    runsIn(update).map(_._2.text) shouldBe Vector("one\n", "two")
    focusOffset(update) shouldBe 5
  }

  "The caret and selection" should "point at characters of the runs" in {
    val text      = "alpha\nbeta gamma"
    val selecting = Cursor(CursorPosition(1, 4), selectionAnchor = Some(CursorPosition(0, 2)))
    val update    = first(stateShowing(Rope(text), selecting)).update
    val runs      = runsIn(update)

    documentIn(update).selection shouldBe Some(TreeSelection(TextStop(runs(0)._1, 2), TextStop(runs(1)._1, 4)))
  }

  it should "rest on the line break at the end of a line, and past the last character at the end of the text" in {
    val text = Rope("ab\ncd")

    val lineEnd = first(stateShowing(text, Cursor(CursorPosition(0, 2)))).update
    documentIn(lineEnd).selection.map(_.focus) shouldBe Some(TextStop(runsIn(lineEnd)(0)._1, 2))
    val textEnd = first(stateShowing(text, Cursor(CursorPosition(1, 2)))).update
    documentIn(textEnd).selection.map(_.focus) shouldBe Some(TextStop(runsIn(textEnd)(1)._1, 2))
  }

  "A later update" should "hold nothing when nothing changed" in {
    val state = stateShowing(Rope("alpha\nbeta"))
    val shown = first(state)

    step(shown.tree, state).update shouldBe TreeUpdate(Vector.empty, shown.update.focus)
  }

  it should "hold only the document when the caret moves" in {
    val text   = Rope("alpha\nbeta")
    val shown  = first(stateShowing(text))
    val update = step(shown.tree, stateShowing(text, Cursor(CursorPosition(1, 1)))).update

    update.nodes.map(_._2.role) shouldBe Vector(TreeRole.Document)
  }

  it should "hold only the edited line's run and the document when a character is typed" in {
    val shown = first(stateShowing(Rope("alpha\nbeta\ngamma")))
    val next  = step(shown.tree, stateShowing(Rope("alpha\nbetas\ngamma"), Cursor(CursorPosition(1, 5))))
    val typed = next.update.nodes.filter(_._2.role == TreeRole.TextRun)

    next.update.nodes should have size 2
    typed.flatMap(_._2.run).map(_.text) shouldBe Vector("betas\n")
    typed.map(_._1) shouldBe Vector(runsIn(shown.update)(1)._1)
  }

  it should "keep the runs of the lines below when a line is split" in {
    val shown = first(stateShowing(Rope("alpha\nbeta\ngamma")))
    val next  = step(shown.tree, stateShowing(Rope("alpha\nbe\nta\ngamma")))
    val ids   = documentIn(next.tree.whole).children

    ids should have size 4
    (ids(0), ids(1), ids(3)) shouldBe (
      runsIn(shown.update)(0)._1,
      runsIn(shown.update)(1)._1,
      runsIn(shown.update)(2)._1
    )
    textOf(next.tree.whole) shouldBe "alpha\nbe\nta\ngamma"
  }

  it should "never name a node it leaves out of the tree" in {
    val shown = first(stateShowing(Rope("a\nb\nc\nd")))
    val next  = step(shown.tree, stateShowing(Rope("a\nd")))
    val whole = nodesOf(next.tree.whole)

    whole.values.flatMap(_.children).toSet shouldBe (whole.keySet - ScreenReaderTree.WindowId)
    next.update.nodes.map(_._1).toSet.diff(whole.keySet) shouldBe empty
  }

  it should "never give a new node the number of one that is gone" in {
    val button = control("surface:a", AccessibilityRole.Button, "A")
    val shown  = showing(ScreenReaderTree.empty, snapshotOf(button))
    val gone   = showing(shown.tree, snapshotOf())
    val other  = showing(gone.tree, snapshotOf(control("surface:b", AccessibilityRole.Button, "B")))
    val used   = shown.update.nodes.map(_._1).toSet - ScreenReaderTree.WindowId

    other.update.nodes.map(_._1).toSet.intersect(used) shouldBe empty
  }

  it should "add up to the same tree as building it afresh" in {
    val texts =
      List("", "one", "one\ntwo", "one two\n", "\n\n", "one\ntwo\nthree\nthree\nthree", "three\nthree", "x" * 500)
    val end = texts.foldLeft((ScreenReaderTree.empty, Map.empty[TreeNodeId, TreeNode])) {
      case ((tree, held), text) =>
        val next    = step(tree, stateShowing(Rope(text)))
        val applied = held ++ next.update.nodes
        val whole   = nodesOf(next.tree.whole)

        whole.foreach((id, node) => applied(id) shouldBe node)
        textOf(next.tree.whole) shouldBe text
        (next.tree, applied)
    }
    textOf(end._1.whole) shouldBe texts.last
  }

  it should "place every run where a tree built afresh does, as the text is edited and scrolled" in {
    val line = "the mage said nothing and watched the rain fall over the harbour "
    val text = Rope((1 to 60).map(n => s"$n $line").mkString("\n"))
    def placed(update: TreeUpdate) =
      val nodes = nodesOf(update)
      documentIn(update).children.map(id => (nodes(id).bounds, nodes(id).run.map(run => run.text -> run.spans)))
    def shownAt(content: Rope, topLine: Int): AppState =
      val state = stateShowing(content, Cursor(CursorPosition(topLine, 0)))
      state.copy(persisted =
        state.persisted.copy(buffers =
          state.persisted.buffers.updatedWith(bufferId)(
            _.map(buffer => buffer.copy(viewport = buffer.viewport.copy(topLine = topLine)))
          )
        )
      )
    def after(content: Rope, at: Int, typed: String): Rope = content.insert(at, typed).getOrElse(fail("outside"))
    val steps = List(
      text                                   -> 0,
      after(text, 3, "x")                    -> 0,
      after(text, 3, "x\n")                  -> 0,
      after(text, 3, "x\n")                  -> 5,
      after(text, 3, "words that wrap " * 5) -> 5,
      after(text, 3, "words that wrap " * 5) -> 0,
      after(text, text.weight, "\nthe end")  -> 50,
      text                                   -> 20
    )

    steps.foldLeft(ScreenReaderTree.empty) {
      case (tree, (content, topLine)) =>
        val state = shownAt(content, topLine)
        val next  = step(tree, state)
        val shown = placed(next.tree.whole)
        shown.flatMap(_._1) should not be empty
        withClue(s"top line $topLine: ")(shown shouldBe placed(first(state).update))
        next.tree
    }
  }

  "A very large document" should "be given as a section that holds the caret" in {
    val lines  = (0 until 30000).map(n => f"line number $n%05d").toVector
    val cursor = Cursor(CursorPosition(15000, 3))
    val update = first(stateShowing(Rope(lines.mkString("\n")), cursor)).update
    val text   = textOf(update)

    text.length should be <= ReadableSection.Limits.Default.characters
    text.substring(focusOffset(update)).takeWhile(_ != '\n') shouldBe lines(15000).drop(3)
  }

  it should "send one run and the document for a key typed inside that section" in {
    val lines  = (0 until 30000).map(n => f"line number $n%05d").toVector
    val cursor = Cursor(CursorPosition(15000, 3))
    val shown  = first(stateShowing(Rope(lines.mkString("\n")), cursor))
    val typed  = lines.updated(15000, "X" + lines(15000)).mkString("\n")

    step(shown.tree, stateShowing(Rope(typed), Cursor(CursorPosition(15000, 4)))).update.nodes.size should be <= 3
  }
