package com.serenity.state.reducers

import com.serenity.state.models.*
import com.serenity.ui.layout.PeekContent

object PeekStateReducer:

  /** Shows `content` above the cursor's line, replacing whatever peek is there and only that one. */
  def show(content: PeekContent, at: CursorPosition, state: AppState): ReducerResult =
    showAt(content, at, SurfacePlacement.AboveCursor, state)

  /** Shows `content` below the cursor's line, replacing whatever peek is there and only that one. */
  def showBelow(content: PeekContent, at: CursorPosition, state: AppState): ReducerResult =
    showAt(content, at, SurfacePlacement.BelowCursor, state)

  private def showAt(
    content: PeekContent,
    at: CursorPosition,
    placement: SurfacePlacement,
    state: AppState
  ): ReducerResult =
    val presentation = SurfacePresentation.Floating(Some(at), placement)
    val inSlot       = (open: UiSurface) => open.isFloatingPeek && CursorSlot.of(open) == CursorSlot.at(placement)
    def peek(id: SurfaceId) =
      UiSurface(id = id, content = toSurfaceContent(content), presentation = presentation, dismissOnMove = true)
    val surfaces = state.runtime.uiSurfaces
    // A peek that replaces the one in its slot keeps that one's id and place, so the change is drawn as that surface's
    // alone: a new id reads as one surface closing and another opening, which redraws the whole frame.
    val (withId, shown) = surfaces.find(inSlot) match
      case Some(replaced) => (state, peek(replaced.id))
      case None =>
        state.allocateSurfaceId match
          case (allocated, id) => (allocated, peek(id))
    val placed =
      if surfaces.exists(_.id == shown.id) then
        surfaces
          .filterNot(open => inSlot(open) && open.id != shown.id)
          .map(open => if open.id == shown.id then shown else open)
      else surfaces.filterNot(inSlot) :+ shown
    ReducerResult.noEffects(withId.copy(runtime = withId.runtime.copy(uiSurfaces = placed)).pushFocusUnlessPeek(shown))

  /** Removes the peeks in every slot and, if one held focus, hands focus back to what held it before -- the active pane
    * if nothing did.
    */
  def dismiss(state: AppState): ReducerResult =
    val dismissed =
      state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.isFloatingPeek)))
    val focusGone = dismissed.persisted.focus match
      case Focus.Surface(surfaceId) => dismissed.surfaceById(surfaceId).isEmpty
      case _                        => false
    ReducerResult.noEffects(if focusGone then dismissed.popFocus else dismissed)

  private def toSurfaceContent(content: PeekContent): SurfaceContent =
    content match
      case PeekContent.QuickInfo(text) =>
        SurfaceContent.QuickInfo(text)
      case PeekContent.FilePreview(path, content) =>
        SurfaceContent.FilePreview(path, content)
      case PeekContent.SymbolDefinition(symbol, location) =>
        SurfaceContent.SymbolDefinition(symbol, location)
      case PeekContent.DirectoryListing(path, entries) =>
        SurfaceContent.DirectoryListing(path, entries)
