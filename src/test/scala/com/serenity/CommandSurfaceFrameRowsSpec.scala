package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{InterfaceDensity, ListRows}
import com.serenity.keystroke.events.*
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CommandSurfaceFrameRowsSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  // Whatever room the window leaves it, the frame is whole rows of its own items: no spare rows above the key hints.
  "A settings group on a surface that draws in pixels" should "end its rows half a cell above the key hints" in {
    val gaps = Heights.map { height =>
      val (items, hint) = itemsAndKeyHint(openedSettingsGroup(height))
      height -> (hint.rect.y - (items.last.rect.y + items.last.rect.height))
    }

    gaps.filterNot(_._2 == 0.5) shouldBe empty
  }

  it should "draw its rows at the three cells its frame was sized for" in {
    val heights = Heights.map(height => itemsAndKeyHint(openedSettingsGroup(height))._1.map(_.rect.height).distinct)

    heights.distinct shouldBe List(List(3.0))
  }

  private val Heights = 24 to 44

  private def openedSettingsGroup(height: Int): AppState =
    val stateManager = createStateManager("CommandSurfaceFrameRowsSpec")
    stateManager
      .updateState(state =>
        state.copy(persisted =
          state.persisted.copy(config =
            state.persisted.config.withInterfaceDensity(InterfaceDensity.Comfortable).withListRows(ListRows.Auto)
          )
        )
      )
      .unsafeRunSync()
    stateManager.applyEvent(ResizeEvent(ViewportSize(100, height))).unsafeRunSync()
    stateManager.applyEvent(ToggleCommandRunner).unsafeRunSync()
    "open settings".foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()
    "density".foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()
    stateManager.getCurrentState.unsafeRunSync()

  /** The item boxes and the key-hint box of the composition the renderer paints for the open command surface. */
  private def itemsAndKeyHint(state: AppState): (List[SurfacePaintBox], SurfacePaintBox) =
    val surface  = state.commandRunnerSurface.getOrElse(fail("Expected a command surface"))
    val viewport = state.runtime.viewportSize.getOrElse(fail("Expected a viewport size"))
    val runner = surface.content match
      case SurfaceContent.CommandPalette(runner) => runner
      case other                                 => fail(s"Expected a command palette, got $other")
    val frame = UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(surface.id))
      .getOrElse(fail("Expected the command surface's scene node"))
      .frameRect
    val config = state.persisted.config
    val boxes = CommandRunnerSurfaceComposition
      .forRunner(
        runner,
        frame,
        config.effectiveCommandRunnerItemGapRows,
        SurfaceFrameLayout.itemTargetRowsFor(surface.content, state),
        showKeyHints = config.surfaceConfig.commandRunnerShowKeyHints,
        headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
      )
      .paintBoxes
    val hint = boxes
      .find(_.text.exists(_.contains("Esc back")))
      .getOrElse(fail(s"Expected a key-hint row among ${boxes.flatMap(_.text)}"))
    (boxes.filter(_.focusId.isDefined), hint)
