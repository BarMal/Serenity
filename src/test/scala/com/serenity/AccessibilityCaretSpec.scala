package com.serenity

import java.util.concurrent.atomic.AtomicInteger
import javax.accessibility.AccessibleText
import javax.swing.JPanel

import com.serenity.richtext.InlineAtom
import com.serenity.rope.{Balance, Leaf, Rope}
import com.serenity.state.models.*
import com.serenity.ui.accessibility.{
  AccessibilityRole,
  AccessibilitySnapshot,
  AccessibleNode,
  AccessibleValue,
  SwingAccessibilityBridge
}
import com.serenity.ui.layout.{LayoutRect, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A screen reader follows the caret and hears selections: the document node carries both, and its proxy shows them. */
class AccessibilityCaretSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val viewport = ViewportSize(100, 30)

  final private class CountingLeaf(text: String, val collected: AtomicInteger) extends Leaf(text):

    override def collect(): String =
      val _ = collected.incrementAndGet()
      super.collect()

  private def stateShowing(content: Rope, cursor: Cursor): AppState =
    val buffer = Buffer(BufferId(1), Document(content)).copy(editing = EditingState.fromCursors(List(cursor)))
    AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = AppState.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0))
        ),
        focus = Focus.EditorPane(PaneId(0))
      )
    )

  private def documentValue(state: AppState): AccessibleValue.DocumentText =
    AccessibilitySnapshot
      .from(state, viewport)
      .nodes
      .collectFirst {
        case AccessibleNode(
              _,
              AccessibilityRole.Document,
              _,
              Some(text: AccessibleValue.DocumentText),
              _,
              _,
              _,
              _,
              _,
              _
            ) =>
          text
      }
      .getOrElse(fail("no document node"))

  private def documentNode(value: AccessibleValue): AccessibilitySnapshot =
    AccessibilitySnapshot(
      List(
        AccessibleNode(
          "pane:0",
          AccessibilityRole.Document,
          "notes.txt",
          Some(value),
          selected = false,
          focused = true,
          LayoutRect(0, 0, 80, 24)
        )
      ),
      Nil
    )

  private def accessibleText(canvas: JPanel): AccessibleText =
    canvas.getAccessibleContext.getAccessibleChild(0).getAccessibleContext.getAccessibleText

  "The document node" should "carry the primary cursor's caret and selection as offsets into its text" in {
    val selecting = Cursor(CursorPosition(1, 2), selectionAnchor = Some(CursorPosition(0, 1)))

    documentValue(stateShowing(Rope("ab\ncd e"), selecting)).selection shouldBe
      AccessibleValue.TextSelection(anchor = 1, focus = 5)
    documentValue(stateShowing(Rope("ab\ncd e"), Cursor(CursorPosition(1, 1)))).selection shouldBe
      AccessibleValue.TextSelection(anchor = 4, focus = 4)
  }

  it should "place the caret without reading the document's text" in {
    val collected = AtomicInteger(0)
    val content   = new CountingLeaf("ab\ncd e", collected)

    documentValue(stateShowing(content, Cursor(CursorPosition(1, 2)))).selection.focus shouldBe 5
    collected.get shouldBe 0
  }

  it should "change when only the caret moves, so the move is published" in {
    val content = Rope("ab\ncd e")
    documentValue(stateShowing(content, Cursor(CursorPosition(0, 0)))) should not be
      documentValue(stateShowing(content, Cursor(CursorPosition(0, 1))))
  }

  "The document proxy" should "show the caret and selection to a screen reader" in {
    val canvas = new JPanel
    val bridge = new SwingAccessibilityBridge(canvas)
    val text   = AccessibleValue.DocumentText(Rope("ab\ncd e"), selection = AccessibleValue.TextSelection(1, 5))

    bridge.publish(documentNode(text))
    val reader = accessibleText(canvas)

    reader.getCaretPosition shouldBe 5
    reader.getSelectionStart shouldBe 1
    reader.getSelectionEnd shouldBe 5
    reader.getSelectedText shouldBe "b\ncd"
  }

  it should "follow a caret moved before anything started reading" in {
    val canvas  = new JPanel
    val bridge  = new SwingAccessibilityBridge(canvas)
    val content = Rope("ab\ncd e")

    bridge.publish(documentNode(AccessibleValue.DocumentText(content)))
    bridge.publish(documentNode(AccessibleValue.DocumentText(content, selection = AccessibleValue.TextSelection(6, 6))))

    accessibleText(canvas).getCaretPosition shouldBe 6
  }

  it should "move the caret without reading the document again when only the caret moved" in {
    val canvas    = new JPanel
    val bridge    = new SwingAccessibilityBridge(canvas)
    val collected = AtomicInteger(0)
    val content   = new CountingLeaf("ab\ncd e", collected)

    bridge.publish(documentNode(AccessibleValue.DocumentText(content)))
    val reader = accessibleText(canvas)
    val reads  = collected.get

    bridge.publish(documentNode(AccessibleValue.DocumentText(content, selection = AccessibleValue.TextSelection(2, 2))))

    reader.getCaretPosition shouldBe 2
    collected.get shouldBe reads
  }

  it should "count the caret in the text a screen reader is given, where rich text drops a placeholder" in {
    val canvas = new JPanel
    val bridge = new SwingAccessibilityBridge(canvas)
    val rich   = Rope(s"a${InlineAtom.OpaqueCharacter}bc")
    val text =
      AccessibleValue.DocumentText(rich, inlineAtomsAsText = true, selection = AccessibleValue.TextSelection(3, 3))

    bridge.publish(documentNode(text))
    val reader = accessibleText(canvas)

    reader.getCaretPosition shouldBe 2
    reader.getAtIndex(AccessibleText.CHARACTER, 2) shouldBe "c"
  }
