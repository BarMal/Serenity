package com.serenity

import java.awt.{Font, Point, Rectangle}
import javax.accessibility.AccessibleText
import javax.swing.{JComponent, JPanel}

import com.serenity.config.AppConfig
import com.serenity.richtext.InlineAtom
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.*
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.accessibility.{
  AccessibilityRole,
  AccessibilitySnapshot,
  AccessibleNode,
  AccessibleValue,
  SwingAccessibilityBridge
}
import com.serenity.ui.layout.{FrameGeometry, Layout, PixelRect, TextGeometry, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A screen reader asks the document proxy where a character is painted, and which character is under a point (#2971):
  * both answer from the geometry of the frame on screen, in the proxy's own coordinates.
  */
class AccessibilityGeometrySpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val monoFont    = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val cellMetrics = TestMeasure.cellMetrics(monoFont)
  private val viewport    = ViewportSize(60, 12)
  private val paneId      = PaneId(0)
  private val bufferId    = BufferId(1)

  private def stateShowing(content: Rope): AppState =
    val buffer = Buffer(bufferId, Document(content))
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
        config = AppConfig.default.withoutStatusLine.withLineNumbers(false)
      )
    )

  private def geometryOf(state: AppState): FrameGeometry =
    val scene = TestMeasure
      .renderCaches()
      .authoritativeScene
      .forState(state, viewport, AwtFonts.spec(monoFont), AwtFonts.spec(monoFont))
    FrameGeometry.of(state, scene, cellMetrics, measuresText = false)

  final private case class Shown(proxy: JComponent, reader: AccessibleText, geometry: FrameGeometry):
    def inProxy(rect: PixelRect): Rectangle =
      Rectangle(rect.xPx - proxy.getX, rect.yPx - proxy.getY, rect.widthPx, rect.heightPx)

    def painted(from: CursorPosition, to: CursorPosition): PixelRect =
      TextGeometry
        .rangeRects(geometry.scene, paneId, from, to, cellMetrics, false)
        .headOption
        .getOrElse(fail(s"nothing painted from $from to $to"))

  private def show(state: AppState, snapshot: AccessibilitySnapshot, published: Option[FrameGeometry]): Shown =
    val canvas = new JPanel
    val bridge = new SwingAccessibilityBridge(canvas, () => published)
    bridge.publish(snapshot, cellMetrics)
    val proxy = canvas.getComponents
      .collectFirst {
        case component: JComponent if component.getName == s"pane:${paneId.value}" => component
      }
      .getOrElse(fail("no document proxy"))
    Shown(proxy, proxy.getAccessibleContext.getAccessibleText, geometryOf(state))

  private def showState(state: AppState): Shown =
    show(state, AccessibilitySnapshot.from(state, viewport), Some(geometryOf(state)))

  "The document proxy" should "say where a character is painted, relative to itself" in {
    val shown = showState(stateShowing(Rope("alpha\nbeta gamma")))

    shown.reader.getCharacterBounds(8) shouldBe shown.inProxy(shown.painted(CursorPosition(1, 2), CursorPosition(1, 3)))
  }

  it should "name the character under a point anywhere across its painted width" in {
    val shown  = showState(stateShowing(Rope("alpha\nbeta gamma")))
    val bounds = shown.reader.getCharacterBounds(8)

    shown.reader.getIndexAtPoint(Point(bounds.x + 1, bounds.y + 1)) shouldBe 8
    shown.reader.getIndexAtPoint(Point(bounds.x + bounds.width - 1, bounds.y + bounds.height - 1)) shouldBe 8
  }

  it should "say nothing of a character scrolled out of sight" in {
    val shown = showState(stateShowing(Rope((0 until 100).map(line => s"line $line").mkString("\n"))))

    shown.reader.getCharacterBounds(shown.reader.getCharCount - 2) shouldBe null
  }

  it should "say nothing until a frame has been painted" in {
    val state = stateShowing(Rope("alpha\nbeta gamma"))
    val shown = show(state, AccessibilitySnapshot.from(state, viewport), None)

    shown.reader.getCharacterBounds(8) shouldBe null
    shown.reader.getIndexAtPoint(Point(1, 1)) shouldBe -1
  }

  it should "count characters as the screen reader is given them, where rich text drops a placeholder" in {
    val content = Rope(s"ab${InlineAtom.OpaqueCharacter}cd")
    val state   = stateShowing(content)
    val node = AccessibleNode(
      s"pane:${paneId.value}",
      AccessibilityRole.Document,
      "notes",
      Some(AccessibleValue.DocumentText(content, inlineAtomsAsText = true, pane = Some(paneId))),
      selected = false,
      focused = true,
      AccessibilitySnapshot
        .from(state, viewport)
        .nodes
        .collectFirst { case found if found.role == AccessibilityRole.Document => found.bounds }
        .getOrElse(fail("no document node"))
    )
    val shown  = show(state, AccessibilitySnapshot(List(node), Nil), Some(geometryOf(state)))
    val bounds = shown.reader.getCharacterBounds(2)

    bounds shouldBe shown.inProxy(shown.painted(CursorPosition(0, 3), CursorPosition(0, 4)))
    shown.reader.getIndexAtPoint(Point(bounds.x + 1, bounds.y + 1)) shouldBe 2
  }
