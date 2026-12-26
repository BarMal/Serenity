package com.serenity.ui.renderer

import java.nio.file.Path

import com.serenity.config.AppConfig
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.TestWorkspaceTrees
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The tab strip is laid out again only when something it is laid out from changes: its tabs (titles, dirty marks,
  * preview), the active tab, the tab under the pointer, the strip's cells or the settings. Typing into a modified buffer
  * changes none of them, so its frames reuse the strip the frame before laid out, and every strip a frame shows is the
  * one a fresh layout gives.
  */
class TabStripMemoSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font   = TestFontSpecs.logical("Monospaced", 12)
  private val paneId = PaneId(0)
  private val names  = List("README.md", "notes.txt", "draft.md")

  private def stateOf(columns: Int = 90): AppState =
    val buffers = names.zipWithIndex.map((name, i) => Buffer.fromFile(BufferId(i + 1), Path.of("/tmp", name), "text\n"))
    val base    = AppState.initial(AppConfig.conventional)
    base.copy(
      persisted = base.persisted.copy(
        buffers = buffers.map(b => b.id -> b).toMap,
        bufferOrder = buffers.map(_.id),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, buffers.head.id)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.light,
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime.copy(viewportSize = Some(ViewportSize(columns, 12)))
    )

  private def typed(state: AppState, text: String): AppState =
    val buffer = state.persisted.buffers(BufferId(1))
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updated(BufferId(1), buffer.copy(document = buffer.document.withContent(Rope(text))))
      )
    )

  private def hovering(state: AppState, tab: Option[BufferId]): AppState =
    state.copy(runtime =
      state.runtime.copy(pointerGesture = state.runtime.pointerGesture.copy(hoveredTab = tab))
    )

  private def strip(state: AppState, caches: com.serenity.state.manager.RenderCaches): ResolvedSurfaceComposition =
    val viewport = state.runtime.viewportSize.getOrElse(fail("expected a viewport"))
    val scene    = caches.authoritativeScene.forState(state, viewport, font, font)
    OverlayViewModel
      .fromState(state, scene, caches.tabBarMeasures)
      .tabBar
      .flatMap(_.composition)
      .getOrElse(fail("expected the tab strip to be shown"))

  "Typing into a modified buffer" should "reuse the strip the frame before laid out" in {
    val caches = TestMeasure.renderCaches()
    val first  = strip(typed(stateOf(), "text\nx"), caches)
    val second = strip(typed(stateOf(), "text\nxy"), caches)
    second should be theSameInstanceAs first
  }

  "Every strip a run of frames shows" should "be the one a fresh layout gives" in {
    val caches = TestMeasure.renderCaches()
    val base   = stateOf()
    val frames = List(
      "the first frame"        -> base,
      "a first keystroke"      -> typed(base, "text\nx"),
      "another keystroke"      -> typed(base, "text\nxy"),
      "a tab hovered"          -> hovering(typed(base, "text\nxy"), Some(BufferId(2))),
      "the hover gone"         -> typed(base, "text\nxy"),
      "another tab active"     -> {
        val state = typed(base, "text\nxy")
        state.copy(persisted =
          state.persisted.copy(layout =
            state.persisted.layout.copy(editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, BufferId(3))))
          )
        )
      },
      "a narrower window"      -> typed(stateOf(columns = 40), "text\nxy"),
      "the settings replaced"  -> {
        val state = typed(base, "text\nxy")
        state.copy(persisted =
          state.persisted.copy(config =
            state.persisted.config.withFontConfig(state.persisted.config.editorConfig.fontConfig.copy(uiFontSize = 20f))
          )
        )
      }
    )
    frames.foreach { (label, state) =>
      withClue(s"$label: ")(strip(state, caches) shouldBe strip(state, TestMeasure.renderCaches()))
    }
  }
