package com.serenity

import com.serenity.command.{FileFinderCommands, NavigationCommands}
import com.serenity.keystroke.events.{Direction, PanelInputEvent}
import com.serenity.rope.Balance
import com.serenity.state.components.{ComponentResult, PinnedPanelComponent}
import com.serenity.state.models.*
import com.serenity.state.reducers.AppEffect
import com.serenity.testkit.TestPaths
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4c: a book-wide outline's keys step over its source rows, and Enter on another source's heading opens it
  * there, or goes to it in the buffer already showing it.
  */
class OutlineBookScopeKeysSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId    = PaneId(0)
  private val surfaceId = SurfaceId("left-panel")
  private val component = PinnedPanelComponent(PanelPosition.Left)
  private val first     = TestPaths.absolute("books/night/01.md")
  private val second    = TestPaths.absolute("books/night/02.md")

  private def baseState(others: Buffer*): AppState =
    val buffer = Buffer.fromString(BufferId(1), "# Arrival\none\n")
    val shown  = buffer.copy(document = buffer.document.copy(filePath = Some(first)))
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = (shown +: others).map(b => b.id -> b).toMap,
        bufferOrder = (shown +: others).map(_.id).toList,
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, BufferId(1))),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = AppState.initial.runtime.copy(viewportSize = Some(ViewportSize(100, 30)))
    )

  private val rows = List(
    Symbol("01.md", SymbolKind.Source, Location(-1, 0, Some(first))),
    Symbol("Arrival", SymbolKind.Heading, Location(0, 0)),
    Symbol("02.md", SymbolKind.Source, Location(-1, 0, Some(second))),
    Symbol("Night", SymbolKind.Heading, Location(4, 0, Some(second)))
  )

  private def docked(highlight: Option[Location], others: Buffer*): AppState =
    val content = SurfaceContent.Outline(rows, highlight, scope = OutlineScope.Book)
    val state   = DockedPanelFixtures.dock(baseState(others*), surfaceId, content, PanelPosition.Left, 30)
    state.copy(persisted = state.persisted.copy(focus = Focus.Surface(surfaceId)))

  private def highlighted(state: AppState): Option[Location] =
    state
      .surfaceById(surfaceId)
      .map(_.content)
      .collect { case outline: SurfaceContent.Outline => outline.activeLocation }
      .flatten

  private def after(event: PanelInputEvent, state: AppState): AppState =
    component.processEvent(event, state) match
      case ComponentResult.StateChange(update) => update(state)
      case other                               => fail(s"Expected a state change, got $other")

  private def effectsOfEnter(state: AppState): List[AppEffect] =
    component.processEvent(PanelInputEvent.Activate, state) match
      case ComponentResult.ReducerUpdate(result) => result.effects
      case other                                 => fail(s"Expected a reducer update, got $other")

  "A book-wide outline" should "step over a source row to the next heading" in {
    highlighted(after(PanelInputEvent.Navigate(Direction.Down), docked(Some(Location(0, 0))))) shouldBe
      Some(Location(4, 0, Some(second)))
  }

  it should "start on the first heading, not the source row above it" in {
    highlighted(after(PanelInputEvent.First, docked(Some(Location(4, 0, Some(second)))))) shouldBe
      Some(Location(0, 0))
  }

  it should "open another source at the heading Enter picks" in {
    effectsOfEnter(docked(Some(Location(4, 0, Some(second))))) shouldBe
      List(AppEffect.ExecuteCommandUnrecorded(FileFinderCommands.openFileAtLine(second, 4)))
  }

  it should "go to the heading in the buffer already showing that source" in {
    val open        = Buffer.fromString(BufferId(2), "x\n\n\n\n# Night\n")
    val shownSecond = open.copy(document = open.document.copy(filePath = Some(second)))

    effectsOfEnter(docked(Some(Location(4, 0, Some(second))), shownSecond)) shouldBe
      List(AppEffect.ExecuteCommandUnrecorded(NavigationCommands.goToBufferLine(BufferId(2), 4)))
  }
