package com.serenity.state.components

import scala.annotation.tailrec

import com.serenity.document.DocumentNavigation
import com.serenity.keystroke.events.{Direction, PanelInputEvent}
import com.serenity.state.models.{AppState, SurfaceContent, UiSurface}
import com.serenity.state.reducers.{AppEffect, ReducerResult}
import com.serenity.ui.layout.{Location, Symbol, SymbolKind, WrappedLineCache}
import com.serenity.ui.widget.{EndBehaviour, ListScroll, SelectableList, WidgetInput}

/** The outline, comments and diagnostics panels' keys: Up/Down/Home/End/PageUp/PageDown move the highlight, stopping at
  * the ends, and bring it back into view if the wheel scrolled it away; Enter opens the highlighted row in the editor
  * as a click would.
  */
private[components] object ListPanelKeys:

  def handle(
    event: PanelInputEvent,
    surface: UiSurface,
    state: AppState,
    visibleRows: Int,
    wrapCache: WrappedLineCache
  ): Option[ComponentResult] =
    listOf(surface.content, state, wrapCache).flatMap { list =>
      event match
        case PanelInputEvent.Activate =>
          list.highlighted.map(location =>
            PanelLocationNavigation.elsewhere(state, location) match
              case Some(command) =>
                ComponentResult.reducerResult(ReducerResult(state, List(AppEffect.ExecuteCommandUnrecorded(command))))
              case None => ComponentResult.updateState(list.open(_, location))
          )
        case other =>
          movement(other).flatMap { input =>
            val (moved, _) = list.rows(visibleRows).update(input, visibleRows)
            pastInert(moved, stepOf(input), visibleRows, list.inert, moved.items.size)
              .flatMap(settled => settled.selectedItem.map(list.highlighting(_, ListScroll(settled.offset))))
              .filterNot(_ == surface.content)
              .map(content => PanelSurfaces.replaced(surface, content))
          }
    }

  /** A list panel's rows as locations, which row is highlighted -- its own highlight, or for an outline or comments the
    * entry the cursor is in -- where it is scrolled to, and what opening a row and highlighting one do.
    */
  final private case class ListPanel(
      locations: Vector[Location],
      highlighted: Option[Location],
      scroll: ListScroll,
      highlighting: (Location, ListScroll) => SurfaceContent,
      open: (AppState, Location) => AppState,
      inert: Location => Boolean = _ => false
  ):

    /** Starts from the rows shown, so a key scrolls only as far as keeping the highlight in view needs. */
    def rows(visibleRows: Int): SelectableList[Location] =
      val selected = highlighted.map(locations.indexOf).filter(_ >= 0)
      SelectableList(
        locations,
        selected,
        offset = scroll.shownOffset(locations.size, selected, visibleRows),
        endBehaviour = EndBehaviour.Stop
      )

  private def listOf(content: SurfaceContent, state: AppState, wrapCache: WrappedLineCache): Option[ListPanel] =
    content match
      case outline @ SurfaceContent.Outline(symbols, active, scroll, _) =>
        val sourceRows = symbols.filter(_.kind == SymbolKind.Source).map(_.location).toSet
        Some(
          ListPanel(
            symbols.map(_.location).toVector,
            active.orElse(cursorEntry(symbols, state)),
            scroll,
            (location, shown) => outline.copy(activeLocation = Some(location), scroll = shown),
            PanelLocationNavigation.editorAt(_, _, wrapCache = wrapCache),
            inert = sourceRows.contains
          )
        )
      case SurfaceContent.Comments(symbols, active, scroll) =>
        Some(
          ListPanel(
            symbols.map(_.location).toVector,
            active.orElse(cursorEntry(symbols, state)),
            scroll,
            (location, shown) => SurfaceContent.Comments(symbols, Some(location), shown),
            PanelLocationNavigation.commentAt(_, _, wrapCache = wrapCache)
          )
        )
      case SurfaceContent.Diagnostics(issues, active, scroll) =>
        Some(
          ListPanel(
            issues.map(_.location).toVector,
            active,
            scroll,
            (location, shown) => SurfaceContent.Diagnostics(issues, Some(location), shown),
            PanelLocationNavigation.editorAt(_, _, wrapCache = wrapCache)
          )
        )
      case _ => None

  /** The entry the cursor is in, which an outline or comments panel highlights until one is picked. */
  private def cursorEntry(symbols: List[Symbol], state: AppState): Option[Location] =
    state.activeCursorPosition.flatMap(DocumentNavigation.currentSymbol(symbols, _)).map(_.location)

  /** `list` moved on by `step` past rows that cannot be highlighted, such as a book outline's source rows; `None` when
    * there is no other row that way, so the highlight stays where it was.
    */
  @tailrec
  private def pastInert(
    list: SelectableList[Location],
    step: Int,
    visibleRows: Int,
    inert: Location => Boolean,
    triesLeft: Int
  ): Option[SelectableList[Location]] =
    list.selectedItem match
      case Some(location) if inert(location) =>
        val next = list.moveBy(step, visibleRows)
        if triesLeft <= 0 || next.selected == list.selected then None
        else pastInert(next, step, visibleRows, inert, triesLeft - 1)
      case _ => Some(list)

  /** Which way to keep going from a row that cannot be highlighted: on in the direction moved, and from either end
    * inwards.
    */
  private def stepOf(input: WidgetInput): Int =
    input match
      case WidgetInput.Up | WidgetInput.PageUp | WidgetInput.Last => -1
      case _                                                      => 1

  private def movement(event: PanelInputEvent): Option[WidgetInput] =
    event match
      case PanelInputEvent.Navigate(Direction.Up)   => Some(WidgetInput.Up)
      case PanelInputEvent.Navigate(Direction.Down) => Some(WidgetInput.Down)
      case PanelInputEvent.First                    => Some(WidgetInput.First)
      case PanelInputEvent.Last                     => Some(WidgetInput.Last)
      case PanelInputEvent.Page(delta) => Some(if delta < 0 then WidgetInput.PageUp else WidgetInput.PageDown)
      case _                           => None
