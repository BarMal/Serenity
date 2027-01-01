package com.serenity.command.menu

import java.nio.file.Paths

import com.serenity.TestWorkspaceTrees
import com.serenity.command.CommandRegistry
import com.serenity.config.{AppMode, ContextMenuContents}
import com.serenity.lsp.config.LanguageId
import com.serenity.state.models.*
import com.serenity.ui.layout.Layout
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the editor's context menu offers: a short list with the rest in submenus, or everything at once. */
class EditorMenuSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val at = CursorPosition(0, 6)

  private def site(mode: AppMode, change: Buffer => Buffer = identity, clicked: CursorPosition = at): EditorMenu.Site =
    val buffer = change(Buffer.fromString(BufferId(1), "alpha beta gamma\nsecond line"))
    val start  = AppState.initial
    val app = start.copy(persisted =
      start.persisted.copy(
        config = start.persisted.config.withAppMode(mode),
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = Layout(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(TestWorkspaceTrees.linear(PaneId(0)))
        ),
        focus = Focus.EditorPane(PaneId(0))
      )
    )
    EditorMenu.Site(app, buffer, clicked)

  private def items(site: EditorMenu.Site, contents: ContextMenuContents): List[MenuBarItem] =
    EditorMenu.items(site, contents, CommandRegistry.withToggleUI, "linux")

  private def short(site: EditorMenu.Site): List[MenuBarItem] = items(site, ContextMenuContents.Short)

  private def namesIn(rows: List[MenuBarItem]): List[String] = rows.flatMap { row =>
    row.action match
      case MenuBarItem.Action.Run(command) => List(command.name)
      case MenuBarItem.Action.Open(inner)  => namesIn(inner)
      case _                               => Nil
  }

  private def submenu(rows: List[MenuBarItem], label: String): List[MenuBarItem] =
    rows.find(_.label == label).map(_.action) match
      case Some(MenuBarItem.Action.Open(inner)) => inner
      case other                                => fail(s"no submenu $label: $other")

  private def selecting(from: Int, to: Int)(buffer: Buffer): Buffer =
    buffer.copy(editing = EditingState.fromCursors(List(Cursor(CursorPosition(0, to), Some(CursorPosition(0, from))))))

  private def inFile(name: String, language: LanguageId)(buffer: Buffer): Buffer =
    buffer.copy(document =
      buffer.document.copy(filePath = Some(Paths.get(name).toAbsolutePath), language = Some(language))
    )

  private val fullOrder = List(
    "copy",
    "cut",
    "paste",
    "select-all",
    "save",
    "save-as",
    "find",
    "replace",
    "bold",
    "italic",
    "underline",
    "heading-1",
    "heading-2",
    "heading-3",
    "paragraph-body",
    "align-left",
    "align-center",
    "align-right",
    "align-justify",
    "goto-line",
    "toggle-bookmark",
    "next-bookmark",
    "previous-bookmark",
    "add-document-comment",
    "delete-document-comment",
    "next-document-comment",
    "previous-document-comment",
    "navigate-back",
    "navigate-forward",
    "next-document-symbol",
    "previous-document-symbol",
    "markdown-preview",
    "toggle-outline-panel"
  )

  "The full menu" should "offer everything it always did, flat and in the same order" in {
    val rows = items(site(AppMode.Prose), ContextMenuContents.Full)
    rows.map(_.label) should have size fullOrder.size
    namesIn(rows) shouldBe fullOrder
    rows.filter(_.startsGroup).flatMap(row => namesIn(List(row))) shouldBe List(
      "save",
      "find",
      "bold",
      "heading-1",
      "align-left",
      "goto-line",
      "add-document-comment",
      "navigate-back",
      "markdown-preview"
    )
  }

  "The short menu" should "keep to the clipboard, notes and three submenus in prose" in {
    val rows = short(site(AppMode.Prose))
    rows.map(_.label) shouldBe
      List("Copy", "Cut", "Paste", "Add Document Comment", "Toggle Bookmark", "Format", "Go To", "More")
    rows.filter(_.startsGroup).map(_.label) shouldBe List("Add Document Comment", "Format")
  }

  it should "grey Copy and Cut out where nothing is selected, as the full menu does not" in {
    def enabled(site: EditorMenu.Site, contents: ContextMenuContents) =
      items(site, contents).filter(row => Set("Copy", "Cut").contains(row.label)).map(_.enabled)
    for mode <- AppMode.values do
      withClue(s"$mode: ") {
        enabled(site(mode), ContextMenuContents.Short) shouldBe List(false, false)
        enabled(site(mode, selecting(6, 10)), ContextMenuContents.Short) shouldBe List(true, true)
        enabled(site(mode), ContextMenuContents.Full) shouldBe List(true, true)
      }
  }

  it should "offer Cut to Darlings where there is a selection to cut" in {
    namesIn(short(site(AppMode.Prose, selecting(6, 10)))) should contain("cut-to-darlings")
    namesIn(short(site(AppMode.Prose))) should not contain "cut-to-darlings"
  }

  it should "lead with the language server's commands in a saved file of code" in {
    val rows = short(site(AppMode.Code, inFile("Main.scala", LanguageId.Scala)))
    rows.map(_.label) shouldBe List(
      "Copy",
      "Cut",
      "Paste",
      "Go to Definition",
      "Find References",
      "Rename Symbol",
      "Toggle Line Comment",
      "Add Document Comment",
      "Toggle Bookmark",
      "Go To",
      "More"
    )
  }

  it should "leave them out where nothing could answer" in {
    namesIn(short(site(AppMode.Code))) should contain noneOf ("lsp-definition", "lsp-references", "lsp-rename")
  }

  it should "offer everything the full menu does, somewhere, but for what cannot apply" in {
    for mode <- AppMode.values do
      withClue(s"$mode: ") {
        val missing = namesIn(items(site(mode), ContextMenuContents.Full)).toSet -- namesIn(short(site(mode)))
        missing shouldBe (Set("delete-document-comment") ++ Option.when(mode == AppMode.Code)("markdown-preview"))
      }
  }

  it should "not offer alignment in Markdown, which has no way to write it" in {
    val format = submenu(short(site(AppMode.Prose, inFile("notes.md", LanguageId.Markdown))), "Format")
    namesIn(format) should contain("bold")
    namesIn(format).filter(_.startsWith("align")) shouldBe Nil
    format.headOption.map(_.startsGroup) shouldBe Some(false)
  }

  it should "offer Delete Document Comment on a comment only" in {
    val commented = (buffer: Buffer) =>
      buffer.copy(annotations =
        buffer.annotations.withNewComment(DocumentComment(CursorPosition(0, 6), CursorPosition(0, 10), "why?"))
      )
    namesIn(short(site(AppMode.Prose, commented))) should contain("delete-document-comment")
    namesIn(short(site(AppMode.Prose, commented, CursorPosition(1, 2)))) should not contain "delete-document-comment"
  }

  it should "show the keys that do the same, as the full menu does" in {
    for contents <- ContextMenuContents.values do
      withClue(s"$contents: ") {
        items(site(AppMode.Prose), contents).find(_.label == "Copy").flatMap(_.accelerator) shouldBe Some("Ctrl+C")
      }
  }
