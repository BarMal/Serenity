package com.serenity.config

import java.nio.file.Files

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.ActivePane
import com.serenity.ui.layout.{Layout, LayoutEngine, ViewportSize}
import com.serenity.{TestTemp, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The minimal layout has nothing between the text and the window, so it asks for a margin at each side. */
class DefaultTextMarginSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(80, 24)

  private def loaded(text: String): AppConfig =
    val file = TestTemp.file("serenity-default-text-margin", ".conf")
    Files.writeString(file, text)
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString)).config

  private def sides(config: AppConfig): (Gutter, Gutter) =
    (config.surfaceConfig.textAreaInsets.left, config.surfaceConfig.textAreaInsets.right)

  /** The columns left free at each side of the text of a window holding one pane. */
  private def freeColumns(config: AppConfig): (Int, Int) =
    val (paneId, bufferId) = (PaneId(0), BufferId(1))
    val base               = AppState.initial(config)
    val state = base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> Buffer.fromString(bufferId, "text")),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        )
      )
    )
    val text = ActivePane.of(state, LayoutEngine.calculateLayout(state, viewport)).contentRect
    (text.x, viewport.width - text.right)

  "The default layout" should "keep two columns free at each side of the text" in {
    freeColumns(AppConfig.default) shouldBe (2, 2)
  }

  it should "run edge to edge when the file asks for that" in {
    val config = loaded("editor.text_area.left = 0\neditor.text_area.right = 0\n")

    freeColumns(config) shouldBe (0, 0)
  }

  "The conventional layout" should "ask for no margin beyond its line numbers'" in {
    sides(AppConfig.conventional) shouldBe (Gutter.Zero, Gutter.Zero)
  }

  "Changing the layout" should "move the margins only where the file sets none" in {
    val written = Set("editor.text_area.left")

    sides(LayoutPreset.rebase(AppConfig.default, UiLayout.Conventional, Set.empty)) shouldBe (Gutter.Zero, Gutter.Zero)
    sides(LayoutPreset.rebase(AppConfig.default, UiLayout.Conventional, written)) shouldBe
      (Gutter.Cells(2), Gutter.Zero)
    sides(LayoutPreset.rebase(AppConfig.conventional, UiLayout.Minimal, Set.empty)) shouldBe
      (Gutter.Cells(2), Gutter.Cells(2))
  }
