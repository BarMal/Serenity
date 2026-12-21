package com.serenity

import java.nio.file.Paths

import com.serenity.command.*
import com.serenity.markdown.MarkdownPreviewCache
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.{PinnedPanelViewModel, TextPanelRow, TextPanelView}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PinnedPanelViewModelSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val root = Paths.get("/repo")

  private val tree = DirectoryTreeData(
    rootPath = root,
    expandedPaths = Set(root, root.resolve("src")),
    entries = Map(
      root -> List(
        DirEntry(root.resolve("src"), "src", isDirectory = true),
        DirEntry(root.resolve("test"), "test", isDirectory = true),
        DirEntry(root.resolve("build.sbt"), "build.sbt", isDirectory = false),
        DirEntry(root.resolve("project"), "project", isDirectory = true)
      ),
      root.resolve("src") -> List(
        DirEntry(root.resolve("src").resolve("main"), "main", isDirectory = true),
        DirEntry(root.resolve("src").resolve("Serenity.scala"), "Serenity.scala", isDirectory = false)
      )
    )
  )

  private val panel = UiSurface(
    id = SurfaceId("directory-tree"),
    content = SurfaceContent.DirectoryTree(
      tree,
      Some(root.resolve("src"))
    ),
    presentation = SurfacePresentation.Docked
  )

  private val terminalPanel = UiSurface(
    id = SurfaceId("terminal"),
    content = SurfaceContent.Terminal("sbt test\ncompile\nrun", cursor = "sbt test\ncompile\nrun".length),
    presentation = SurfacePresentation.Docked
  )

  private val outlineSymbols = List(
    Symbol("Serenity", SymbolKind.Class, Location(1, 1)),
    Symbol("render", SymbolKind.Method, Location(10, 3)),
    Symbol("state", SymbolKind.Variable, Location(20, 5)),
    Symbol("Chapter 1", SymbolKind.Heading, Location(30, 0))
  )

  private val outlinePanel = UiSurface(
    id = SurfaceId("outline"),
    content = SurfaceContent.Outline(outlineSymbols),
    presentation = SurfacePresentation.Docked
  )

  private val commentSymbols = List(
    Symbol("Comment: Revise opening", SymbolKind.Comment, Location(2, 0)),
    Symbol("Comment: Tighten pacing", SymbolKind.Comment, Location(15, 4))
  )

  private val commentsPanel = UiSurface(
    id = SurfaceId("comments"),
    content = SurfaceContent.Comments(commentSymbols),
    presentation = SurfacePresentation.Docked
  )

  private val diagnosticsPanel = UiSurface(
    id = SurfaceId("diagnostics"),
    content = SurfaceContent.Diagnostics(
      List(
        Diagnostic("Unused import", DiagnosticSeverity.Warning, Location(2, 1)),
        Diagnostic("Type mismatch", DiagnosticSeverity.Error, Location(8, 4)),
        Diagnostic("Can inline", DiagnosticSeverity.Info, Location(12, 2))
      )
    ),
    presentation = SurfacePresentation.Docked
  )

  "PinnedPanelViewModel.resolve" should "shape directory trees for wide panel geometry, with no panel title (#2511 item 3)" in {
    val view = PinnedPanelViewModel.resolve(panel, LayoutRect(0, 0, 60, 10))

    view.title shouldBe empty
    view.rows.map(_.plainText) shouldBe List(
      "▾ repo",
      "  ▾ src",
      "    ▹ main",
      "    Serenity.scala",
      "  ▹ test",
      "  build.sbt",
      "  ▹ project"
    )
    view.rows.count(_.selected) shouldBe 1
    view.rows.find(_.selected).map(_.plainText) shouldBe Some("  ▾ src")
  }

  it should "shape directory trees for tall panel geometry" in {
    val view = PinnedPanelViewModel.resolve(panel, LayoutRect(0, 0, 18, 40))

    view.title shouldBe empty
    view.rows.map(_.plainText) shouldBe List(
      "▾ repo",
      "  ▾ src",
      "    ▹ main",
      "    Serenity.scala",
      "  ▹ test",
      "  build.sbt",
      "  ▹ project"
    )
  }

  it should "shape directory trees for square panel geometry" in {
    val view = PinnedPanelViewModel.resolve(panel, LayoutRect(0, 0, 24, 20))

    view.title shouldBe empty
    view.rows.map(_.plainText) shouldBe List(
      "▾ repo",
      "  ▾ src",
      "    ▹ main",
      "    Serenity.scala",
      "  ▹ test",
      "  build.sbt",
      "  ▹ project"
    )
  }

  it should "shape directory trees for compact panel geometry" in {
    val view = PinnedPanelViewModel.resolve(panel, LayoutRect(0, 0, 14, 4))

    view.title shouldBe empty
    view.rows.map(_.plainText) shouldBe List("▾ repo", "  ▾ src")
  }

  it should "shape terminal content differently for wide and compact geometry" in {
    val wide    = PinnedPanelViewModel.resolve(terminalPanel, LayoutRect(0, 0, 60, 8))
    val compact = PinnedPanelViewModel.resolve(terminalPanel, LayoutRect(0, 0, 14, 4))

    wide.title shouldBe "terminal"
    wide.rows.map(_.plainText) shouldBe List("sbt test", "compile", "run")

    compact.title shouldBe "terminal"
    compact.rows.map(_.plainText) shouldBe List("3 lines", "line 3")
  }

  it should "derive non-empty content row slots for a panel composed via the generic RowsSurfaceComposition adapter" in {
    val view = PinnedPanelViewModel.resolve(terminalPanel, LayoutRect(0, 0, 60, 8))

    view.contentRowSlots should not be empty
    view.contentRowSlots.map(_.kind) shouldBe List(
      SurfaceContentRowKind.Item(0),
      SurfaceContentRowKind.Item(1),
      SurfaceContentRowKind.Item(2)
    )
  }

  it should "derive real content row slots for a panel composed via a RowCompositionSupport-based *SurfaceComposition" in {
    // `DirectoryTreeSurfaceComposition` is bespoke (never the generic `RowsSurfaceComposition` adapter), but it paints
    // its rows through `RowCompositionSupport` at the exact same `SurfaceFrameLayout.contentRowSlotsFor` position
    // `EditorLayoutContract`'s own, independent row-slot geometry derives -- so, unlike a menu/toolbar-shaped bespoke
    // composition (`CommandRunnerSurfaceComposition`, ...), its `contentRowSlots` must recover the real, per-row
    // slots, not report none (issue #1683).
    val view = PinnedPanelViewModel.resolve(panel, LayoutRect(0, 0, 60, 10))

    view.rows should not be empty
    view.contentRowSlots.map(_.kind) shouldBe view.rows.indices.map(SurfaceContentRowKind.Item.apply).toList
  }

  it should "preserve resolved header and footer rows separately from item rows" in {
    // `ContextMenu` is used as the fixture here purely because it's a content kind whose resolver still produces a
    // header, item rows, and a footer all at once (unlike `ModalWorkflow`, which paints entirely via
    // `ModalSurfaceComposition` -- issue #819 -- and is never itself dockable, see `PanelStateReducer`).
    val save = Command.typed("save", "Save file", CommandIntent.File(FileIntent.SaveCurrentFile), label = "Save")
    val find = Command.typed("find", "Find text", CommandIntent.Edit(EditIntent.FindInCurrentFile), label = "Find")
    val menuPanel = UiSurface(
      id = SurfaceId("context-menu-panel"),
      content = SurfaceContent.ContextMenu(
        ContextMenu(
          title = "editor",
          targetFocus = Focus.EditorPane(PaneId(0)),
          items = List(
            ContextMenuItem(save.name, save.label, save),
            ContextMenuItem(find.name, find.label, find)
          ),
          selectedIndex = 1
        )
      ),
      presentation = SurfacePresentation.Docked
    )

    val view = PinnedPanelViewModel.resolve(menuPanel, LayoutRect(0, 0, 40, 8))

    view.title shouldBe "editor"
    view.header.map(_.plainText) shouldBe Some("editor")
    view.rows.map(_.plainText) shouldBe List("Save", "Find")
    view.footer.map(_.plainText) shouldBe Some("2/2")
  }

  it should "capture the resolved content rectangle from the pinned surface content" in {
    val rect = LayoutRect(0, 0, 24, 8)

    val view = PinnedPanelViewModel.resolve(panel, rect)

    view.contentRect.shouldBe(Some(SurfaceFrameLayout.forContent(rect, panel.content).contentRect))
  }

  it should "position rows from an explicit pinned panel content rect via its composition" in {
    val view = TextPanelView(
      rect = LayoutRect(0, 0, 12, 8),
      contentRect = Some(LayoutRect(2, 3, 6, 4)),
      title = "panel",
      rows = List(TextPanelRow("A"), TextPanelRow("B"), TextPanelRow("C")),
      header = Some(TextPanelRow("head")),
      footer = Some(TextPanelRow("foot"))
    )

    view.composition.paintBoxes
      .map(box => box.kind -> box.rect.y.toInt)
      .shouldBe(
        List(
          SurfacePaintKind.Heading -> 3,
          SurfacePaintKind.Text    -> 4,
          SurfacePaintKind.Text    -> 5,
          SurfacePaintKind.Footer  -> 6
        )
      )
  }

  it should "derive a title rect from the explicit pinned panel content rect" in {
    val view = TextPanelView(
      rect = LayoutRect(0, 0, 12, 8),
      contentRect = Some(LayoutRect(2, 3, 6, 4)),
      title = "panel",
      rows = List(TextPanelRow("A"))
    )

    view.titleRect.shouldBe(LayoutRect(2, 0, 6, 1))
  }

  it should "shape outline content differently for tall and wide geometry" in {
    val tall = PinnedPanelViewModel.resolve(outlinePanel, LayoutRect(0, 0, 18, 40))
    val wide = PinnedPanelViewModel.resolve(outlinePanel, LayoutRect(0, 0, 60, 10))

    tall.title shouldBe "outline"
    tall.rows.map(_.plainText) shouldBe List(
      "Class Serenity",
      "Method render",
      "Variable state",
      "Heading Chapter 1"
    )

    wide.title shouldBe "outline"
    wide.rows.map(_.plainText) shouldBe List("Serenity | render | state | Chapter 1")
  }

  it should "mark the active outline symbol in tall and wide panel geometry" in {
    val activePanel = outlinePanel.copy(content = SurfaceContent.Outline(outlineSymbols, Some(Location(10, 3))))
    val tall        = PinnedPanelViewModel.resolve(activePanel, LayoutRect(0, 0, 18, 40))
    val wide        = PinnedPanelViewModel.resolve(activePanel, LayoutRect(0, 0, 60, 10))

    tall.rows.map(_.plainText) shouldBe List(
      "Class Serenity",
      "> Method render",
      "Variable state",
      "Heading Chapter 1"
    )
    tall.rows.map(_.selected) shouldBe List(false, true, false, false)
    wide.rows.map(_.plainText) shouldBe List("Serenity | [render] | state | Chapter 1")
    wide.rows.map(_.selected) shouldBe List(true)
  }

  it should "derive the active outline symbol from the editor cursor when state is available" in {
    val initialState = AppState.initial
    val state = initialState.copy(persisted =
      initialState.persisted.copy(buffers =
        initialState.persisted.buffers.updated(
          BufferId(0),
          initialState.persisted
            .buffers(BufferId(0))
            .copy(editing = EditingState(List(CursorPosition(12, 1))))
        )
      )
    )

    val view = PinnedPanelViewModel.resolve(outlinePanel, LayoutRect(0, 0, 18, 40), state, MarkdownPreviewCache())

    view.rows.map(_.plainText) shouldBe List(
      "Class Serenity",
      "> Method render",
      "Variable state",
      "Heading Chapter 1"
    )
  }

  it should "prefer an explicit outline active location when state is available" in {
    val initialState = AppState.initial
    val state = initialState.copy(persisted =
      initialState.persisted.copy(buffers =
        initialState.persisted.buffers.updated(
          BufferId(0),
          initialState.persisted
            .buffers(BufferId(0))
            .copy(editing = EditingState(List(CursorPosition(12, 1))))
        )
      )
    )
    val hoveredPanel = outlinePanel.copy(content = SurfaceContent.Outline(outlineSymbols, Some(Location(30, 0))))

    val view = PinnedPanelViewModel.resolve(hoveredPanel, LayoutRect(0, 0, 18, 40), state, MarkdownPreviewCache())

    view.rows.map(_.plainText) shouldBe List(
      "Class Serenity",
      "Method render",
      "Variable state",
      "> Heading Chapter 1"
    )
  }

  it should "shape comments content differently for tall and wide geometry" in {
    val tall = PinnedPanelViewModel.resolve(commentsPanel, LayoutRect(0, 0, 18, 40))
    val wide = PinnedPanelViewModel.resolve(commentsPanel, LayoutRect(0, 0, 60, 10))

    tall.title shouldBe "comments"
    tall.rows.map(_.plainText) shouldBe List(
      "Comment: Revise opening",
      "Comment: Tighten pacing"
    )

    wide.title shouldBe "comments"
    wide.rows.map(_.plainText) shouldBe List("Comment: Revise opening | Comment: Tighten pacing")
  }

  it should "mark the active comment in tall and wide panel geometry" in {
    val activePanel = commentsPanel.copy(content = SurfaceContent.Comments(commentSymbols, Some(Location(15, 4))))
    val tall        = PinnedPanelViewModel.resolve(activePanel, LayoutRect(0, 0, 18, 40))
    val wide        = PinnedPanelViewModel.resolve(activePanel, LayoutRect(0, 0, 60, 10))

    tall.rows.map(_.plainText) shouldBe List(
      "Comment: Revise opening",
      "> Comment: Tighten pacing"
    )
    tall.rows.map(_.selected) shouldBe List(false, true)
    wide.rows.map(_.plainText) shouldBe List("Comment: Revise opening | [Comment: Tighten pacing]")
    wide.rows.map(_.selected) shouldBe List(true)
  }

  it should "derive the active comment location from the editor cursor when state is available" in {
    val initialState = AppState.initial
    val state = initialState.copy(persisted =
      initialState.persisted.copy(buffers =
        initialState.persisted.buffers.updated(
          BufferId(0),
          initialState.persisted
            .buffers(BufferId(0))
            .copy(editing = EditingState(List(CursorPosition(15, 4))))
        )
      )
    )

    val view = PinnedPanelViewModel.resolve(commentsPanel, LayoutRect(0, 0, 18, 40), state, MarkdownPreviewCache())

    view.rows.map(_.plainText) shouldBe List(
      "Comment: Revise opening",
      "> Comment: Tighten pacing"
    )
  }

  it should "shape diagnostics content differently for wide and compact geometry" in {
    val wide    = PinnedPanelViewModel.resolve(diagnosticsPanel, LayoutRect(0, 0, 60, 10))
    val compact = PinnedPanelViewModel.resolve(diagnosticsPanel, LayoutRect(0, 0, 14, 4))

    wide.title shouldBe "diagnostics"
    wide.rows.map(_.plainText) shouldBe List("1 error | 1 warning | 1 info")

    compact.title shouldBe "diagnostics"
    compact.rows.map(_.plainText) shouldBe List("3 issues", "1 error")
  }

  it should "mark the active diagnostic in tall and square panel geometry" in {
    val activePanel = diagnosticsPanel.copy(
      content = SurfaceContent.Diagnostics(
        List(
          Diagnostic("Unused import", DiagnosticSeverity.Warning, Location(2, 1)),
          Diagnostic("Type mismatch", DiagnosticSeverity.Error, Location(8, 4)),
          Diagnostic("Can inline", DiagnosticSeverity.Info, Location(12, 2))
        ),
        Some(Location(8, 4))
      )
    )

    val tall   = PinnedPanelViewModel.resolve(activePanel, LayoutRect(0, 0, 18, 40))
    val square = PinnedPanelViewModel.resolve(activePanel, LayoutRect(0, 0, 24, 20))

    tall.rows.map(_.selected) shouldBe List(false, true, false)
    square.rows.map(_.selected) shouldBe List(false, false, true, false)
  }
end PinnedPanelViewModelSpec
