package com.serenity.ui.renderer

import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.config.AppConfig
import com.serenity.config.AppConfigOps.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{CompositionPreview, CompositionRevisions}
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{FramePixels, SkiaFrames, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The hairline between two groups of a context menu, as pixels from the real renderer. */
class ContextMenuDividerRenderSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(80, 24)
  private val bufferId = BufferId(1)
  private val paneId   = PaneId(0)
  private val codeFont = BundledFontSpecs.monaspaceNeon(14.0f)
  private val metrics  = TestMeasure.cellMetrics(codeFont)
  private val command  = Command.typed("copy", "Copy", CommandIntent.Edit(EditIntent.Copy), label = "Copy")

  private val menu = ContextMenu(
    title = "editor",
    targetFocus = Focus.EditorPane(paneId),
    items = List("one" -> false, "two" -> false, "three" -> true, "four" -> false, "five" -> true).map((name, starts) =>
      ContextMenuItem.running(name, name, command, startsGroup = starts)
    )
  )

  private val menuSurface = UiSurface(
    id = SurfaceId("context-menu"),
    content = SurfaceContent.ContextMenu(menu),
    presentation = SurfacePresentation.Floating(Some(CursorPosition(0, 1)), SurfacePlacement.BelowCursor)
  )

  private def frameWith(dividers: Boolean): FramePixels =
    val base = AppState.initial(AppConfig.default.withContextMenuDividers(dividers))
    val state = base.copy(
      persisted = base.persisted.copy(
        buffers = Map(bufferId -> Buffer.fromString(bufferId, "text")),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.dark,
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime.copy(viewportSize = Some(viewport), uiSurfaces = List(menuSurface))
    )
    val widthPx  = viewport.width * metrics.charWidth
    val heightPx = viewport.height * metrics.lineHeight
    val frame    = SkiaFrames.newFrame(widthPx, heightPx)
    val caches   = TestMeasure.renderCaches()
    val surface  = SkiaFrames.surfaceOver(frame, metrics, codeFont, widthPx, heightPx, 1.0, persists = false, caches)
    RendererEntryPoints.render(
      CompositionPreview.displayed(
        state,
        new CompositionRevisions
      ),
      cursorVisible = false,
      surface,
      viewport,
      codeFont,
      codeFont,
      metrics,
      None,
      caches
    )
    surface.flush()
    frame

  "A context menu with dividers" should "differ from one without only by a hairline above each later group" in {
    val (on, off) = (frameWith(dividers = true), frameWith(dividers = false))
    val changedRows = (0 until on.heightPx).filter(y =>
      (0 until on.widthPx).exists(x => (on.rgbAt(x, y) & 0xffffff) != (off.rgbAt(x, y) & 0xffffff))
    )

    changedRows should have size 2
    changedRows.map(_ % metrics.lineHeight).distinct shouldBe List(0)
    (changedRows(1) - changedRows(0)) shouldBe 2 * metrics.lineHeight
  }
