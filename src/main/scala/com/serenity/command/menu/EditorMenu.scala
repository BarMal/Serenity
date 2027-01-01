package com.serenity.command.menu

import com.serenity.command.*
import com.serenity.config.ContextMenuContents
import com.serenity.state.models.{AppState, Buffer, BufferKind, CursorPosition, EditingContext}

/** What the editor's context menu offers at a place in a document. */
object EditorMenu:

  /** `clicked` is where in `buffer` the menu is opened. */
  final case class Site(app: AppState, buffer: Buffer, clicked: CursorPosition):

    /** Where a command that acts at a place will act: at the click, unless that was on the selection. */
    def actsAt: CursorPosition =
      if isOnSelection(buffer, clicked) then buffer.editing.cursors.head.position else clicked

  def isOnSelection(buffer: Buffer, at: CursorPosition): Boolean =
    buffer.primarySelection.exists(_.contains(at))

  def items(
    site: Site,
    contents: ContextMenuContents,
    registry: CommandRegistry,
    osName: String
  ): List[MenuBarItem] =
    val context = site.app.editingContext
    val entries = contents match
      case ContextMenuContents.Full => full
      case ContextMenuContents.Short =>
        applying(if context.isCodeWorkspace then shortCode else shortProse, site, registry)
    val keys = MenuAccelerators.of(site.app.persisted.config.inputConfig.hotkeyConfig)
    MenuModel
      .resolve(MenuSpec(List(MenuTitle.Editor -> entries)), registry, context.mode, context.shell)
      .flatMap(MenuBarItems.of(_, site.app, registry, canUndo = false, canRedo = false, keys, osName))
      .map(item => if contents == ContextMenuContents.Short then shortened(item, site) else item)

  private def group(names: String*): List[MenuEntry] = names.toList.map(name => MenuEntry.Item(CommandId(name)))

  private def grouped(groups: List[MenuEntry]*): List[MenuEntry] =
    groups.toList.flatMap(MenuEntry.Separator :: _).drop(1)

  private val clipboard = group("copy", "cut", "paste")
  private val marks     = group("bold", "italic", "underline")
  private val headings  = group("heading-1", "heading-2", "heading-3", "paragraph-body")
  private val alignment = group("align-left", "align-center", "align-right", "align-justify")
  private val files     = group("save", "save-as")
  private val symbols   = group("next-document-symbol", "previous-document-symbol")
  private val views     = group("markdown-preview", "toggle-outline-panel")

  private val full = grouped(
    clipboard ++ group("select-all"),
    files,
    group("find", "replace"),
    marks,
    headings,
    alignment,
    group("goto-line", "toggle-bookmark", "next-bookmark", "previous-bookmark"),
    group("add-document-comment", "delete-document-comment", "next-document-comment", "previous-document-comment"),
    group("navigate-back", "navigate-forward") ++ symbols,
    views
  )

  private val notes = group("add-document-comment", "delete-document-comment", "toggle-bookmark")

  private val goTo = MenuEntry.Submenu(
    MenuTitle.GoTo,
    grouped(
      group("goto-line", "navigate-back", "navigate-forward"),
      symbols,
      group("next-bookmark", "previous-bookmark"),
      group("next-document-comment", "previous-document-comment")
    )
  )

  private val more = MenuEntry.Submenu(MenuTitle.More, grouped(group("select-all", "find", "replace"), views, files))

  private val shortProse = grouped(
    clipboard ++ group("cut-to-darlings"),
    notes,
    List(MenuEntry.Submenu(MenuTitle.Format, grouped(marks, headings, alignment)), goTo, more)
  )

  private val shortCode = grouped(
    clipboard,
    group("lsp-definition", "lsp-references", "lsp-rename"),
    group("toggle-line-comment"),
    notes,
    List(goTo, more)
  )

  private def applying(entries: List[MenuEntry], site: Site, registry: CommandRegistry): List[MenuEntry] =
    entries.flatMap {
      case item @ MenuEntry.Item(id)          => registry.findCommand(id.value).filter(applies(_, site)).map(_ => item)
      case MenuEntry.Submenu(title, children) => Some(MenuEntry.Submenu(title, applying(children, site, registry)))
      case other                              => Some(other)
    }

  private def applies(command: Command, site: Site): Boolean =
    MenuItemState.of(command, site.app, canUndo = false, canRedo = false).enabled && (command.intent match
      case CommandIntent.RichText(RichTextIntent.SetRichTextParagraphAlignment(_)) =>
        EditingContext.bufferKind(site.buffer) != BufferKind.Markdown
      case CommandIntent.View(ViewIntent.OpenMarkdownPreview) => site.app.editingContext.isProseWorkspace
      case CommandIntent.Comments(CommentsIntent.DeleteDocumentComment) =>
        site.buffer.annotations
          .shownComments(site.app.runtime.resolvedCommentsVisible)
          .exists(_.contains(site.actsAt))
      case CommandIntent.Lsp(_) =>
        site.buffer.document.filePath.isDefined && site.buffer.document.language.isDefined
      case _ => true)

  /** As the short menu has it: in its own words where a command's label says less than it can, and Copy and Cut for a
    * selection only, though their keys take the line without one.
    */
  private def shortened(item: MenuBarItem, site: Site): MenuBarItem =
    val symbol = if site.app.editingContext.isProseWorkspace then "Section" else "Symbol"
    item.action match
      case MenuBarItem.Action.Open(inner) =>
        item.copy(action = MenuBarItem.Action.Open(inner.map(shortened(_, site))))
      case MenuBarItem.Action.Run(command) =>
        command.name match
          case "copy" | "cut"             => item.copy(enabled = site.buffer.primarySelection.isDefined)
          case "lsp-definition"           => item.copy(label = "Go to Definition")
          case "next-document-symbol"     => item.copy(label = s"Next $symbol")
          case "previous-document-symbol" => item.copy(label = s"Previous $symbol")
          case _                          => item
      case _ => item
