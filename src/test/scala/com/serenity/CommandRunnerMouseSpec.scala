package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.command.{CommandRunner, CommandSurfaceItem}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.InterfaceDensity
import com.serenity.keystroke.events.*
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CommandRunnerMouseSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  // #2577: Ctrl+P opens the command picker, so the runner surface whose rows these hit-test is the Settings surface's,
  // whose root lists the settings groups.
  "Command runner mouse interaction" should "highlight the settings row under the pointer" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30))).unsafeRunSync()
    stateManager.applyEvent(RunCommand("open-settings")).unsafeRunSync()
    // The persistent key-hint footer (issue #931, Stage 3) defaults on and reserves a row, shifting which absolute
    // item rows fit in the window -- disabled here since this test is about row hit-testing mechanics, not the
    // footer feature, and every row math below assumes the pre-Stage-3 window size.
    disableCommandRunnerKeyHints(stateManager)

    val point = settingsGroupPoint(stateManager.getCurrentState.unsafeRunSync(), 2)

    stateManager.applyEvent(MouseMove(point.x, point.y)).unsafeRunSync()

    runnerFrom(stateManager.getCurrentState.unsafeRunSync()).selectedIndex shouldBe 2
  }

  it should "ignore mouse movement over a configured blank item gap" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30))).unsafeRunSync()
    stateManager
      .updateState(state =>
        state.copy(persisted =
          state.persisted.copy(config =
            state.persisted.config
              .withInterfaceDensity(InterfaceDensity.Compact)
              .withCommandRunnerItemGapRows(Some(1))
          )
        )
      )
      .unsafeRunSync()
    stateManager.applyEvent(RunCommand("open-settings")).unsafeRunSync()

    val before         = stateManager.getCurrentState.unsafeRunSync()
    val itemPoint      = commandRunnerItemPoint(before, 0)
    val selectedBefore = runnerFrom(before).selectedIndex

    stateManager.applyEvent(MouseMove(itemPoint.x, itemPoint.y + 1)).unsafeRunSync()

    runnerFrom(stateManager.getCurrentState.unsafeRunSync()).selectedIndex shouldBe selectedBefore
  }

  it should "open the settings group at its fractional floating pixel offset" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30))).unsafeRunSync()
    stateManager
      .updateState(state =>
        state.copy(persisted =
          state.persisted.copy(config = state.persisted.config.withCommandRunnerCursorGapRows(Some(0.5)))
        )
      )
      .unsafeRunSync()
    stateManager.applyEvent(RunCommand("open-settings")).unsafeRunSync()

    val before = stateManager.getCurrentState.unsafeRunSync()
    val point  = shiftedCommandRunnerItemPoint(before, 0)

    stateManager
      .applyEvent(MouseClick(point.x, point.y, pixelX = Some(point.pixelX), pixelY = Some(point.pixelY)))
      .unsafeRunSync()

    openedGroup(stateManager.getCurrentState.unsafeRunSync()) shouldBe Some(groupAt(before, 0))
  }

  it should "ignore a pixel click in a fractional shifted item gap" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 34))).unsafeRunSync()
    stateManager
      .updateState(state =>
        state.copy(persisted =
          state.persisted.copy(config =
            state.persisted.config
              .withCommandRunnerCursorGapRows(Some(0.5))
              .withCommandRunnerItemGapRows(Some(0.5))
          )
        )
      )
      .unsafeRunSync()
    stateManager.applyEvent(RunCommand("open-settings")).unsafeRunSync()
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    stateManager.applyEvent(MoveDown).unsafeRunSync()

    val before         = stateManager.getCurrentState.unsafeRunSync()
    val point          = shiftedCommandRunnerItemGapPoint(before, 0)
    val selectedBefore = runnerFrom(before).selectedIndex

    stateManager
      .applyEvent(MouseClick(point.x, point.y, pixelX = Some(point.pixelX), pixelY = Some(point.pixelY)))
      .unsafeRunSync()

    val after = stateManager.getCurrentState.unsafeRunSync()
    runnerFrom(after).selectedIndex shouldBe selectedBefore
    openedGroup(after) shouldBe None
  }

  it should "open the group painted under a pixel click where a fractional item gap floors its row" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30))).unsafeRunSync()
    stateManager
      .updateState(state =>
        state.copy(persisted =
          state.persisted.copy(config =
            state.persisted.config
              .withCommandRunnerCursorGapRows(Some(0.5))
              .withCommandRunnerItemGapRows(Some(0.5))
          )
        )
      )
      .unsafeRunSync()
    stateManager.applyEvent(RunCommand("open-settings")).unsafeRunSync()

    val before  = stateManager.getCurrentState.unsafeRunSync()
    val painted = paintedItemRects(before).lift(1).getOrElse(fail("Expected a second painted item"))
    // The top fifth of the second row: painted, but before where a fractional 2.5-row step would start it.
    val pixelY = math.round(painted.top + 0.2 * floatingMetrics(before).lineHeight).toInt
    val pixelX = math.round(painted.left + 1.0).toInt

    stateManager
      .applyEvent(
        MouseClick(
          math.floor(pixelX / floatingMetrics(before).charWidth).toInt,
          math.floor(pixelY / floatingMetrics(before).lineHeight).toInt,
          pixelX = Some(pixelX),
          pixelY = Some(pixelY)
        )
      )
      .unsafeRunSync()

    openedGroup(stateManager.getCurrentState.unsafeRunSync()) shouldBe Some(groupAt(before, 1))
  }

  it should "open the settings group clicked under the pointer" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30))).unsafeRunSync()
    stateManager.applyEvent(RunCommand("open-settings")).unsafeRunSync()

    val point  = settingsGroupPoint(stateManager.getCurrentState.unsafeRunSync(), 1)
    val before = stateManager.getCurrentState.unsafeRunSync()

    stateManager.applyEvent(MouseClick(point.x, point.y)).unsafeRunSync()

    openedGroup(stateManager.getCurrentState.unsafeRunSync()) shouldBe Some(groupAt(before, 1))
  }

  // issue #931: category tabs are retired -- there is no tab row left to click, so this test (and the mouse
  // hit-testing it exercised, `commandPaletteCategoryAt`) is removed rather than adapted.

  // issue #1059: a drilled-in settings group renders on the one command-runner surface now (no second floating
  // submenu surface), so this hit-tests against that surface directly.
  // issue #1057: previously entered the (now-removed) "settings-language" group via a "language" search; retargeted
  // to "settings-status-line" (still present, plain OptionItem children -- unlike "settings-ui-font", none of them is
  // itself an expandable group, so there's no inline group-preview row competing for space in the capped floating
  // surface height, issue #1045).
  it should "highlight the focused submenu row under the pointer" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    openStatusLineSubmenu(stateManager)
    // See the equivalent comment on "highlight the command row under the pointer" above.
    disableCommandRunnerKeyHints(stateManager)

    val before = stateManager.getCurrentState.unsafeRunSync()
    val point  = commandRunnerItemPoint(before, 2)

    stateManager.applyEvent(MouseMove(point.x, point.y)).unsafeRunSync()

    runnerFrom(stateManager.getCurrentState.unsafeRunSync()).settingsSurfaceSelectedIndex shouldBe 2
  }

  // issue #1059: hovering a not-yet-entered group's preview rows, and clicking within them to select or enter a
  // child without a real click on the group itself, were both second-floating-surface interactions
  // (RunnerSelectPreviewSubmenuItem, dispatched against a previewOnly CommandPaletteSubmenu surface). The capped
  // group preview that replaces that surface is inline, static, and explicitly never independently
  // selectable/focusable (SurfaceContentResolver's groupPreviewRows), so there is no mouse interaction left to test
  // here -- entering a group is only ever a direct click/submit on the group's own row, covered by "execute the
  // focused submenu row clicked under the pointer" below and the palette's ordinary row-click tests above.

  // issue #1057: previously entered the (now-removed) "settings-language" group and clicked "Plain Text" to observe
  // the buffer's language change. Retargeted to "settings-ui-font"'s nested font-family group -- still a real
  // settings-tree submenu of CommandItems, and a click on one still executes it and closes the runner the same way.
  // The specific family clicked isn't hardcoded (font availability is environment-dependent); the assertion is that
  // clicking row 0 sets the UI font to whichever family renders there.
  it should "execute the focused submenu row clicked under the pointer" in {
    val stateManager = createStateManager("CommandRunnerMouseSpec")

    openUiFontFamilySubmenu(stateManager)

    val before = stateManager.getCurrentState.unsafeRunSync()
    val expectedFamily = runnerFrom(before).focusedSubmenuItems
      .lift(0)
      .collect { case CommandSurfaceItem.CommandItem(command, _) => command.label }
      .getOrElse(fail("Expected at least one UI font family"))
    val point = commandRunnerItemPoint(before, 0)

    stateManager.applyEvent(MouseClick(point.x, point.y)).unsafeRunSync()

    val after = stateManager.getCurrentState.unsafeRunSync()
    after.persisted.config.editorConfig.fontConfig.uiFontFamily shouldBe expectedFamily
    after.commandRunnerSurface shouldBe None
  }

  final private case class Point(x: Int, y: Int, pixelX: Int = 0, pixelY: Int = 0)

  /** Where the renderer's own composition puts the settings group at `index`: the Settings root pushes every row below
    * the selected group down by its preview and scrolls to keep the selection visible, so a displayed row number is not
    * the group's index.
    */
  private def settingsGroupPoint(state: AppState, index: Int): Point =
    val surface  = state.commandRunnerSurface.getOrElse(fail("Expected command runner surface"))
    val viewport = state.runtime.viewportSize.getOrElse(fail("Expected viewport size"))
    val frame = UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(surface.id))
      .getOrElse(fail("Expected the command runner scene node"))
      .frameRect
    val config = state.persisted.config
    val region = CommandRunnerSurfaceComposition
      .forRunner(
        runnerFrom(state),
        frame,
        config.effectiveCommandRunnerItemGapRows,
        SurfaceFrameLayout.itemTargetRowsFor(surface.content, config),
        showKeyHints = config.surfaceConfig.commandRunnerShowKeyHints,
        headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
      )
      .hitRegions
      .find(region => CommandRunnerSurfaceComposition.absoluteIndexOf(region.focusId).contains(index))
      .getOrElse(fail(s"Expected a painted row for settings group $index"))
    Point(region.rect.x.toInt, math.ceil(region.rect.y).toInt)

  private def commandRunnerItemPoint(state: AppState, displayedItemRow: Int): Point =
    val surface = state.commandRunnerSurface.getOrElse(fail("Expected command runner surface"))
    overlayItemPoint(state, surface.id, displayedItemRow)

  private def overlayItemPoint(state: AppState, surfaceId: SurfaceId, displayedItemRow: Int): Point =
    val viewport = state.runtime.viewportSize.getOrElse(fail("Expected viewport size"))
    val layout   = LayoutEngine.calculateLayoutWithUI(state, viewport)
    val contract = EditorLayoutContract.from(state, viewport, layout)
    val contentRect = contract
      .overlayContentRect(surfaceId)
      .getOrElse(fail(s"Expected overlay content rect for ${surfaceId.value}"))
    val rowY = contract
      .overlayRowSlots(surfaceId)
      .collectFirst { case SurfaceContentRowSlot(SurfaceContentRowKind.Item(`displayedItemRow`), y) => y }
      .getOrElse(fail(s"Expected overlay item row $displayedItemRow for ${surfaceId.value}"))
    Point(x = contentRect.x + 1, y = rowY)

  private def shiftedCommandRunnerItemPoint(state: AppState, displayedItemRow: Int): Point =
    val rect    = paintedItemRects(state).lift(displayedItemRow).getOrElse(fail(s"Expected item $displayedItemRow"))
    val metrics = floatingMetrics(state)
    val pixelY  = math.round((rect.top + rect.bottom) / 2.0).toInt
    Point(
      x = math.floor(rect.left / metrics.charWidth).toInt,
      y = math.floor(pixelY / metrics.lineHeight).toInt,
      pixelX = math.round(rect.left + 1.0).toInt,
      pixelY = pixelY
    )

  /** The middle of the first gap the renderer actually paints between two items at or after `displayedItemRow`. */
  private def shiftedCommandRunnerItemGapPoint(state: AppState, displayedItemRow: Int): Point =
    val metrics = floatingMetrics(state)
    val (current, next) = paintedItemRects(state)
      .drop(displayedItemRow)
      .zip(paintedItemRects(state).drop(displayedItemRow + 1))
      .find((current, next) => next.top - current.bottom >= 2.0)
      .getOrElse(fail(s"Expected a painted gap after item $displayedItemRow"))
    val pixelY = math.round((current.bottom + next.top) / 2.0).toInt
    Point(
      x = math.floor(current.left / metrics.charWidth).toInt,
      y = math.floor(pixelY / metrics.lineHeight).toInt,
      pixelX = math.round(current.left + 1.0).toInt,
      pixelY = pixelY
    )

  final private case class PaintedRect(left: Double, top: Double, bottom: Double)

  /** The item boxes as the renderer paints them, in pixels: the composition's own boxes, shifted by the floating offset
    * the overlay is drawn at.
    */
  private def paintedItemRects(state: AppState): List[PaintedRect] =
    val surface  = state.commandRunnerSurface.getOrElse(fail("Expected command runner surface"))
    val viewport = state.runtime.viewportSize.getOrElse(fail("Expected viewport size"))
    val layout   = LayoutEngine.calculateLayoutWithUI(state, viewport)
    val node = UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(surface.id))
      .getOrElse(fail("Expected the command runner's scene node"))
    val metrics  = floatingMetrics(state)
    val offsetPx = FloatingSurfaceGeometry.signedRowOffsetPixels(layout.floatingOverlayOffsetRows(surface.id), metrics)
    CommandRunnerSurfaceComposition
      .forRunner(
        runnerFrom(state),
        node.frameRect,
        state.persisted.config.effectiveCommandRunnerItemGapRows,
        SurfaceFrameLayout.itemTargetRowsFor(surface.content, state.persisted.config),
        showKeyHints = state.persisted.config.surfaceConfig.commandRunnerShowKeyHints,
        headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
      )
      .paintBoxes
      .filter(_.focusId.isDefined)
      .map(box =>
        PaintedRect(
          left = box.rect.x * metrics.charWidth,
          top = math.round(box.rect.y * metrics.lineHeight) + offsetPx,
          bottom = math.round((box.rect.y + box.rect.height) * metrics.lineHeight) + offsetPx
        )
      )

  private def floatingMetrics(state: AppState): CellMetrics =
    TestMeasure.cellMetrics(FontLoader.previewCodeSpec(state.persisted.config.editorConfig.fontConfig))

  /** Enters "settings-status-line" (search "status line" exact-matches its label; issue #1057 -- was
    * "settings-language", then "settings-cursor" until the status line took over its segment rows).
    */
  private def disableCommandRunnerKeyHints(stateManager: com.serenity.state.manager.StateManager): Unit =
    stateManager
      .updateState(state =>
        state
          .copy(persisted = state.persisted.copy(config = state.persisted.config.withCommandRunnerShowKeyHints(false)))
      )
      .unsafeRunSync()

  private def openStatusLineSubmenu(stateManager: com.serenity.state.manager.StateManager): Unit =
    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30))).unsafeRunSync()
    stateManager.applyEvent(ToggleCommandRunner).unsafeRunSync()
    "status line".foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()

  /** Enters "settings-ui-font" (search "ui font" exact-matches its label), then descends one level further into its
    * nested font-family group (selected by default -- it's that group's first child).
    */
  private def openUiFontFamilySubmenu(stateManager: com.serenity.state.manager.StateManager): Unit =
    stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30))).unsafeRunSync()
    stateManager.applyEvent(ToggleCommandRunner).unsafeRunSync()
    "ui font".foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()
    stateManager.applyEvent(Enter).unsafeRunSync()

  private def groupAt(state: AppState, index: Int): String =
    runnerFrom(state).visibleItems
      .lift(index)
      .collect { case group: CommandSurfaceItem.GroupItem => group.id }
      .getOrElse(fail(s"Expected a settings group at row $index"))

  private def openedGroup(state: AppState): Option[String] =
    runnerFrom(state).activeSettingsSurface.map(_.current.groupId)

  private def runnerFrom(state: AppState): CommandRunner =
    state.commandRunnerSurface
      .flatMap {
        _.content match
          case SurfaceContent.CommandPalette(runner) => Some(runner)
          case _                                     => None
      }
      .getOrElse(fail("Expected command runner"))
