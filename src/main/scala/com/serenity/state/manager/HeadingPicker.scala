package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.command.{Command, FileFinderCommands, NavigationCommands}
import com.serenity.document.SectionWordCounts
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.layout.{OutlineIndent, Symbol, SymbolKind}
import com.serenity.ui.widget.Loadable

/** Go to Heading (#3225): the focused document's headings, shown as the outline shows them, to jump to one. When the
  * document is one of a book's sources, every source's headings are listed, in the book's order.
  */
object HeadingPicker:

  val Title: String      = "Go to Heading"
  val NoHeadings: String = "No headings in this document"
  val Unreadable: String = "couldn't read"

  /** `state` with the picker open over the focused document's headings, or `None` when no document has focus. */
  def withPickerOpened(state: AppState): Option[AppState] =
    state.focusedBufferId.flatMap(state.persisted.buffers.get).map { buffer =>
      val choices = bookChoices(state, buffer).getOrElse(documentChoices(state, buffer))
      val picker  = ListPicker.filterable(Title, choices)
      val shown   = if choices.isEmpty then picker.copy(items = Loadable.Empty(NoHeadings)) else picker
      ModalStateReducer.show(Modal.ListPicker(shown), state).state
    }

  def isOpen(state: AppState): Boolean =
    state.modalSurface.exists(_.content match
      case SurfaceContent.ModalWorkflow(Modal.ListPicker(picker)) => picker.title == Title
      case _                                                      => false)

  /** One source's headings with where picking each one goes. */
  final private case class Listed(file: Path, headings: Either[BookSource.Unread, List[(Symbol, Command)]])

  private def documentChoices(state: AppState, buffer: Buffer): List[ListChoice] =
    val headings   = focusedHeadings(state, buffer)
    val shallowest = OutlineIndent.shallowestLevel(headings)
    headings.map(heading =>
      choice(heading, shallowest, None, NavigationCommands.goToBufferLine(buffer.id, heading.location.line))
    )

  /** The focused document is counted through the outline's memo; another open source is counted afresh, since the memo
    * holds one document's sections at a time.
    */
  private def bookChoices(state: AppState, focused: Buffer): Option[List[ListChoice]] =
    for
      book <- state.runtime.bookOutline
      path <- focused.document.filePath.map(_.toAbsolutePath.normalize)
      if book.contains(path)
    yield
      val openByPath = state.persisted.buffers.values
        .flatMap(buffer => buffer.document.filePath.map(_.toAbsolutePath.normalize -> buffer))
        .toMap
      val listed = book.sources.toList.map { source =>
        openByPath.get(source.path) match
          case Some(open) =>
            val headings =
              if open.id == focused.id then focusedHeadings(state, open)
              else
                SectionWordCounts.attach(
                  open.document.content,
                  PanelSymbolLookup.outlineSymbolsForBuffer(open).filter(_.kind == SymbolKind.Heading)
                )
            Listed(
              source.path,
              Right(headings.map(h => h -> NavigationCommands.goToBufferLine(open.id, h.location.line)))
            )
          case None =>
            Listed(
              source.path,
              source.headings.map(_.map(h => h -> FileFinderCommands.openFileAtLine(source.path, h.location.line)))
            )
      }
      val shallowest = OutlineIndent.shallowestLevel(listed.flatMap(_.headings.toOption.toList.flatten.map(_._1)))
      listed.flatMap { entry =>
        val name = fileName(entry.file)
        entry.headings match
          case Right(headings) => headings.map((heading, action) => choice(heading, shallowest, Some(name), action))
          case Left(_) =>
            List(
              ListChoice(
                name,
                Some(Unreadable),
                FileFinderCommands.openFile(entry.file),
                disabledReason = Some(Unreadable)
              )
            )
      }

  private def focusedHeadings(state: AppState, buffer: Buffer): List[Symbol] =
    PanelSymbolLookup.countedOutlineSymbols(state, buffer).filter(_.kind == SymbolKind.Heading)

  private def choice(heading: Symbol, shallowest: Int, file: Option[String], action: Command): ListChoice =
    val detail =
      file.toList ++ (s"line ${heading.location.line + 1}" :: heading.words.map(SectionWordCounts.described).toList)
    ListChoice(OutlineIndent.indented(heading, shallowest), Some(detail.mkString(" · ")), action)

  private def fileName(path: Path): String =
    Option(path.getFileName).fold(path.toString)(_.toString)
