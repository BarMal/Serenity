package com.serenity.state.manager

import com.serenity.command.NavigationCommands
import com.serenity.document.SectionWordCounts
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.layout.{OutlineIndent, SymbolKind}
import com.serenity.ui.widget.Loadable

/** Go to Heading (#3225): the focused document's headings, shown as the outline shows them, to jump to one. */
object HeadingPicker:

  val Title: String      = "Go to Heading"
  val NoHeadings: String = "No headings in this document"

  /** `state` with the picker open over the focused document's headings, or `None` when no document has focus. */
  def withPickerOpened(state: AppState): Option[AppState] =
    state.focusedBufferId.flatMap(state.persisted.buffers.get).map { buffer =>
      val headings   = PanelSymbolLookup.countedOutlineSymbols(state, buffer).filter(_.kind == SymbolKind.Heading)
      val shallowest = OutlineIndent.shallowestLevel(headings)
      val choices = headings.map { heading =>
        ListChoice(
          OutlineIndent.indented(heading, shallowest),
          Some(
            (s"line ${heading.location.line + 1}" :: heading.words.map(SectionWordCounts.described).toList)
              .mkString(" · ")
          ),
          NavigationCommands.goToBufferLine(buffer.id, heading.location.line)
        )
      }
      val picker = ListPicker.filterable(Title, choices)
      val shown  = if choices.isEmpty then picker.copy(items = Loadable.Empty(NoHeadings)) else picker
      ModalStateReducer.show(Modal.ListPicker(shown), state).state
    }
