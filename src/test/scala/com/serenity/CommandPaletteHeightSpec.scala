package com.serenity

import com.serenity.config.AppConfigOps.*
import com.serenity.config.InterfaceDensity
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.ActivePane
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How tall the command palette is: its frame follows the viewport (#1045) and the interface density decides how many
  * rows fit inside it; an explicit `command_runner.visible_rows` still pins it exactly.
  */
class CommandPaletteHeightSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  "The command palette" should "apply interface density to editor spacing and overlay height" in {
    val runner = com.serenity.command.CommandRunner.empty.activate(
      com.serenity.command.CommandRegistry.default,
      com.serenity.ChromeOn.config
    )
    val commandSurface = UiSurface(
      SurfaceId("command-runner"),
      SurfaceContent.CommandPalette(runner),
      SurfacePresentation.Floating(Some(CursorPosition(0, 0)), SurfacePlacement.BelowCursor)
    )
    val paneId   = PaneId(0)
    val bufferId = BufferId(1)
    val baseState = AppState
      .initial(com.serenity.ChromeOn.config)
      .copy(
        persisted = AppState
          .initial(com.serenity.ChromeOn.config)
          .persisted
          .copy(
            buffers = Map(bufferId -> Buffer.fromString(bufferId, "alpha\nbeta\ngamma")),
            bufferOrder = List(bufferId),
            layout = Layout(
              editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
              activeEditorPaneId = Some(paneId),
              workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
            ),
            focus = Focus.EditorPane(paneId)
          ),
        runtime = AppState.initial(com.serenity.ChromeOn.config).runtime.copy(uiSurfaces = List(commandSurface))
      )
    def withDensity(density: InterfaceDensity): AppState =
      baseState.copy(persisted =
        baseState.persisted.copy(config = baseState.persisted.config.withInterfaceDensity(density))
      )
    val compactState  = withDensity(InterfaceDensity.Compact)
    val spaciousState = withDensity(InterfaceDensity.Spacious)
    val compact       = LayoutEngine.calculateLayout(compactState, ViewportSize(120, 30))
    val comfortable   = LayoutEngine.calculateLayout(baseState, ViewportSize(120, 30))
    val spacious      = LayoutEngine.calculateLayout(spaciousState, ViewportSize(120, 30))

    ActivePane.textRect(compactState, compact) shouldBe ActivePane.textRect(baseState, comfortable)
    // Spacious widens the line-number gutter's left margin and padding by one cell each (issue #1542 re-scope:
    // `AppState.effectiveLineNumberMarginLeft`/`effectiveLineNumberPadding` now scale with `interfaceDensity`, the
    // same `SpacingScale.densityMultiplier` every other density-aware piece of UI chrome already uses), so the editor
    // panel's left edge sits two cells further in at Spacious than at Compact/Comfortable, and is that much narrower.
    ActivePane.textRect(spaciousState, spacious).x shouldBe ActivePane.textRect(baseState, comfortable).x + 2
    ActivePane.textRect(spaciousState, spacious).width shouldBe ActivePane.textRect(baseState, comfortable).width - 2
    compact.gutterRect.map(_.height) shouldBe Some(1)
    spacious.gutterRect.map(_.height) shouldBe Some(2)
    // The palette's frame follows the viewport (#1045); density decides how many items fit inside it.
    def itemSlots(layout: CalculatedLayout, density: InterfaceDensity): Int =
      val densityState = baseState.copy(persisted =
        baseState.persisted.copy(config = baseState.persisted.config.withInterfaceDensity(density))
      )
      EditorLayoutContract
        .from(densityState, ViewportSize(120, 30), layout)
        .overlayRowSlots(commandSurface.id)
        .count(slot => slot.kind.isInstanceOf[SurfaceContentRowKind.Item])
    itemSlots(compact, InterfaceDensity.Compact) should be > itemSlots(comfortable, InterfaceDensity.Comfortable)
    itemSlots(spacious, InterfaceDensity.Spacious) should be <= itemSlots(comfortable, InterfaceDensity.Comfortable)
  }

  it should "grow the command palette with the viewport rather than capping it at a few rows (#1045)" in {
    val runner = com.serenity.command.CommandRunner.empty.activate(
      com.serenity.command.CommandRegistry.default,
      com.serenity.ChromeOn.config
    )
    val commandSurface = UiSurface(
      SurfaceId("command-runner"),
      SurfaceContent.CommandPalette(runner),
      SurfacePresentation.Floating(Some(CursorPosition(0, 0)), SurfacePlacement.BelowCursor)
    )
    val paneId   = PaneId(0)
    val bufferId = BufferId(1)
    val state = AppState
      .initial(com.serenity.ChromeOn.config)
      .copy(
        persisted = AppState
          .initial(com.serenity.ChromeOn.config)
          .persisted
          .copy(
            buffers = Map(bufferId -> Buffer.fromString(bufferId, "alpha")),
            bufferOrder = List(bufferId),
            layout = Layout(
              editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
              activeEditorPaneId = Some(paneId),
              workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
            ),
            focus = Focus.EditorPane(paneId)
          ),
        runtime = AppState.initial(com.serenity.ChromeOn.config).runtime.copy(uiSurfaces = List(commandSurface))
      )
    def itemSlots(viewport: ViewportSize): Int =
      val layout = LayoutEngine.calculateLayout(state, viewport)
      EditorLayoutContract
        .from(state, viewport, layout)
        .overlayRowSlots(commandSurface.id)
        .count(slot => slot.kind.isInstanceOf[SurfaceContentRowKind.Item])
    def frameHeight(viewport: ViewportSize): Int =
      LayoutEngine.calculateLayout(state, viewport).belowCursorOverlayRect.map(_.height).getOrElse(0)

    // At least 20 rows of items: ten 2-row items before two-line rows took 3 cells, so fewer, taller items now.
    itemSlots(ViewportSize(120, 60)) * SurfaceFrameLayout.itemTargetRowsFor(
      commandSurface.content,
      state
    ) should be >= 20
    itemSlots(ViewportSize(120, 60)) should be > itemSlots(ViewportSize(120, 30))
    // Never more than the configured share of the space below the caret, and never fewer than the density's minimum.
    frameHeight(ViewportSize(120, 60)) should be <= 36
    itemSlots(ViewportSize(120, 12)) should be >= 1
    // An explicit override is still honoured exactly (`command_runner.visible_rows`).
    val pinned = state.copy(persisted =
      state.persisted.copy(config = state.persisted.config.withCommandRunnerVisibleRows(Some(4)))
    )
    LayoutEngine.calculateLayout(pinned, ViewportSize(120, 60)).belowCursorOverlayRect.map(_.height) shouldBe
      LayoutEngine.calculateLayout(pinned, ViewportSize(120, 30)).belowCursorOverlayRect.map(_.height)
  }
