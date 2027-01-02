package com.serenity.state.reducers

import com.serenity.keystroke.events.*
import com.serenity.state.models.*
import com.serenity.ui.layout.SurfaceAction
import com.serenity.ui.widget.{TextField, TextFieldOutcome, WidgetInput}

/** Find modal input: typing, deletes, paste, Left/Right and Home/End edit the query through its `TextField`, and each
  * change to the query's text or options asks for the match nearest the caret (a preview the view goes to) and, once
  * the query settles, for all of them; the caret stays where it was while the query is typed. Enter, Down and find-next
  * take the caret to the match on screen, then step to the next one after it; Up and find-previous go to the one before
  * the caret; Ctrl+Home/Ctrl+End jump to the ends of the results, as does clicking one. Escape puts the view back where
  * find opened if no match was taken. Also applies search results computed asynchronously by the find-search effect.
  */
private[reducers] object ModalFindReducer:
  import ModalEventReducer.{currentModal, dismissToPane, updateModal}

  def reduce(event: ModalInputEvent, currentState: AppState): ReducerResult =
    event match
      case ModalDismiss => ReducerResult.noEffects(dismissToPane(withOriginRestored(currentState)))
      case _ =>
        currentModal(currentState) match
          case Some((id, find: Modal.Find)) =>
            event match
              case ModalToggleFindOption(option) =>
                updateFindQuery(currentState, id, find.query, find.options.toggled(option))
              case ModalActionClick(SurfaceAction.ToggleFindOption(option)) =>
                updateFindQuery(currentState, id, find.query, find.options.toggled(option))
              case _ =>
                queryEditing(event, currentState).fold(navigated(event, id, find, currentState))(
                  edited(id, find, _, currentState)
                )
          case _ => ReducerResult.noEffects(currentState)

  private def queryEditing(event: ModalInputEvent, state: AppState): Option[WidgetInput] =
    event match
      case ModalInsertChar(char)          => Some(WidgetInput.Insert(char))
      case ModalDeleteBackward            => Some(WidgetInput.DeleteBackward)
      case ModalDeleteForward             => Some(WidgetInput.DeleteForward)
      case ModalDeleteWordBackward        => Some(WidgetInput.DeleteWordBackward)
      case ModalDeleteWordForward         => Some(WidgetInput.DeleteWordForward)
      case ModalPaste                     => state.runtime.clipboard.map(WidgetInput.InsertText(_))
      case ModalNavigate(Direction.Left)  => Some(WidgetInput.Left)
      case ModalNavigate(Direction.Right) => Some(WidgetInput.Right)
      case ModalLineStart                 => Some(WidgetInput.First)
      case ModalLineEnd                   => Some(WidgetInput.Last)
      case _                              => None

  private def edited(id: SurfaceId, find: Modal.Find, input: WidgetInput, state: AppState): ReducerResult =
    val (query, outcome) = find.query.update(input)
    outcome match
      case Some(TextFieldOutcome.Changed(_)) => updateFindQuery(state, id, query, find.options)
      case _ if query == find.query          => ReducerResult.noEffects(state)
      case _ => ReducerResult.noEffects(updateModal(state, id, find.copy(query = query)))

  private def navigated(event: ModalInputEvent, id: SurfaceId, find: Modal.Find, state: AppState): ReducerResult =
    val move: Option[Either[FindDirection, Int]] = event match
      case ModalFindNext | ModalNavigate(Direction.Down)   => Some(Left(FindDirection.Forward))
      case ModalFindPrevious | ModalNavigate(Direction.Up) => Some(Left(FindDirection.Backward))
      case ModalSubmit                                     => Some(Left(FindDirection.Forward))
      case ModalFirst                                      => Some(Right(0))
      case ModalLast                                       => Some(Right(find.results.length - 1))
      case ModalActionClick(SurfaceAction.SelectFindResult(index)) if find.results.indices.contains(index) =>
        Some(Right(index))
      case _ => None
    val result = move
      .filter(_ => find.query.text.nonEmpty)
      .fold(ReducerResult.noEffects(state)) {
        case Left(FindDirection.Forward) if awaitingSearch(state, find) => searchedOnEnter(state, id, find)
        case Left(FindDirection.Forward) if shownElsewhere(state, find).isDefined =>
          ReducerResult.noEffects(taken(state, id, find, shownElsewhere(state, find)))
        case Left(direction) if find.results.nonEmpty || find.preview.isDefined =>
          ReducerResult.noEffects(stepped(state, id, find, direction))
        case Left(_)      => ReducerResult.noEffects(selected(state, id, find, find.results, 0))
        case Right(index) => ReducerResult.noEffects(selected(state, id, find, find.results, index))
      }
    if result.state eq state then result else result.copy(state = followingShown(id, result.state))

  /** With live search off, a query nothing has been looked for yet: Enter asks for its matches. */
  private def awaitingSearch(state: AppState, find: Modal.Find): Boolean =
    !state.persisted.config.editorConfig.find.liveSearch && find.results.isEmpty && find.preview.isEmpty &&
      FindPattern.compile(find.query.text, find.options).isRight

  private def searchedOnEnter(state: AppState, id: SurfaceId, find: Modal.Find): ReducerResult =
    (for
      bufferId <- activeBufferId(state)
      buffer   <- state.persisted.buffers.get(bufferId)
    yield ReducerResult.withEffect(
      state,
      AppEffect.Workflow(
        WorkflowEffect.RefreshFind(
          searchRequest(id, bufferId, buffer, find.query.text, find.options, FindSearchPurpose.Seed)
        )
      )
    )).getOrElse(ReducerResult.noEffects(state))

  /** The match on screen, while the caret is not on it (no match has been taken since the query changed) and the text
    * still matches there: an edit may have moved other text under it, and then Enter steps from the caret instead.
    */
  private def shownElsewhere(state: AppState, find: Modal.Find): Option[FindResult] =
    activeBuffer(state).flatMap { buffer =>
      find.preview
        .orElse(find.results.lift(find.currentIndex))
        .filterNot(shown => buffer.editing.cursorPositions.headOption.map(FindResult.at).contains(shown))
        .filter(shown => FindSearch.stillMatches(buffer.document.content, find.query.text, shown, find.options))
    }

  private def taken(state: AppState, id: SurfaceId, find: Modal.Find, shown: Option[FindResult]): AppState =
    shown.fold(state) { target =>
      val results = if find.results.contains(target) then find.results else Vector(target)
      selected(state, id, withPreview(find, None), results, results.indexOf(target))
    }

  private def stepped(state: AppState, id: SurfaceId, find: Modal.Find, direction: FindDirection): AppState =
    activeBuffer(state).fold(state) { buffer =>
      val current = FindState(find.query.text, find.results, find.currentIndex, find.options, find.capped)
      FindNavigation.step(buffer.document.content, current, buffer.editing.cursors.head.position, direction) match
        case Some(next) =>
          selected(state, id, withPreview(withCapped(find, next.capped), None), next.results, next.currentIndex)
        case None => selected(state, id, find, Vector.empty, 0)
    }

  /** Whether find still asks what `request` asked, of the same text in the active buffer. */
  def requestStillCurrent(state: AppState, request: FindSearchRequest): Boolean =
    askingFind(state, request).isDefined && askedBuffer(state, request).isDefined

  private def askingFind(state: AppState, request: FindSearchRequest): Option[Modal.Find] =
    state.runtime.uiSurfaces.collectFirst {
      case UiSurface(id, SurfaceContent.ModalWorkflow(find: Modal.Find), _, _)
          if id == request.surfaceId && find.query.text == request.query && find.options == request.options =>
        find
    }

  private def askedBuffer(state: AppState, request: FindSearchRequest): Option[Buffer] =
    state.persisted.buffers
      .get(request.bufferId)
      .filter(buffer => buffer.document.content.eq(request.content) && activeBufferId(state).contains(request.bufferId))

  def applyFindSearchResults(
    state: AppState,
    request: FindSearchRequest,
    results: Vector[FindResult],
    capped: Boolean
  ): AppState =
    (askingFind(state, request), askedBuffer(state, request)) match
      case (Some(find), Some(buffer)) =>
        val firstAtOrAfterCaret = FindResultSet.indexAtOrAfter(results, buffer.editing.cursors.head.position)
        val landed              = withCapped(find, capped)
        val updated = request.purpose match
          case FindSearchPurpose.Preview => previewed(state, request.surfaceId, find, results.headOption)
          case FindSearchPurpose.Seed if !state.persisted.config.editorConfig.find.liveSearch =>
            selected(state, request.surfaceId, landed, results, firstAtOrAfterCaret)
          case FindSearchPurpose.Seed | FindSearchPurpose.Refresh =>
            synced(state, request.surfaceId, withPreview(landed, None), results, firstAtOrAfterCaret)
        if updated eq state then state else followingShown(request.surfaceId, updated)
      case _ => state

  /** The nearest match while the query is still typed, highlighted alone; a preview that lands once every match has is
    * dropped, so it cannot take their highlights away.
    */
  private def previewed(state: AppState, id: SurfaceId, find: Modal.Find, nearest: Option[FindResult]): AppState =
    if find.results.nonEmpty then state
    else
      val modalState = updateModal(state, id, withPreview(find, nearest))
      nearest match
        case Some(target) =>
          updateActiveBuffer(modalState)(
            _.copy(findState = Some(FindState(find.query.text, Vector(target), 0, find.options)))
          )
        case None => clearActiveFindState(modalState)

  /** The find panel anchored to the match it shows (else the caret), below it and flipping above near the pane's foot,
    * so the match the view went to is never under the panel.
    */
  private def followingShown(id: SurfaceId, state: AppState): AppState =
    val target = shownMatch(state)
      .map(shown => CursorPosition(shown.line, shown.column))
      .orElse(activeBuffer(state).flatMap(_.editing.cursorPositions.headOption))
    target.fold(state) { position =>
      state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.map {
        case surface @ UiSurface(`id`, _, SurfacePresentation.Floating(_, placement), _) =>
          surface.copy(presentation = SurfacePresentation.Floating(Some(position), placement))
        case other => other
      }))
    }

  /** The match the view should show: the preview, else the current result. */
  def shownMatch(state: AppState): Option[FindResult] =
    openFind(state).flatMap((_, find) => find.preview.orElse(find.results.lift(find.currentIndex)))

  /** Before Escape closes find: the view goes back to where find opened, unless a match was taken (the caret moved). */
  private def withOriginRestored(state: AppState): AppState =
    openFind(state).flatMap(_._2.origin).fold(state) { origin =>
      activeBuffer(state)
        .filter(_.editing.cursorPositions.headOption.contains(origin.caret))
        .fold(state)(_ => updateActiveBuffer(state)(_.copy(viewport = origin.viewport)))
    }

  def refreshDue(before: AppState, after: AppState): Option[FindSearchRequest] =
    for
      (id, find) <- openFind(after)
      if find.query.text.nonEmpty && FindPattern.compile(find.query.text, find.options).isRight
      bufferId <- activeBufferId(after)
      buffer   <- after.persisted.buffers.get(bufferId)
      opened  = !openFind(before).exists(_._1 == id)
      changed = before.persisted.buffers.get(bufferId).forall(!_.document.content.eq(buffer.document.content))
      if opened || changed
    yield searchRequest(id, bufferId, buffer, find.query.text, find.options, FindSearchPurpose.Refresh)

  private def openFind(state: AppState): Option[(SurfaceId, Modal.Find)] =
    state.runtime.uiSurfaces.collectFirst {
      case UiSurface(id, SurfaceContent.ModalWorkflow(find: Modal.Find), _, _) => id -> find
    }

  /** A changed query asks for its nearest match, then for every match once it settles. The last query's highlights stay
    * until the new ones land, so they do not blink out between keys.
    */
  private def updateFindQuery(state: AppState, id: SurfaceId, query: TextField, options: FindOptions): ReducerResult =
    val origin     = openFind(state).flatMap(_._2.origin)
    val queryState = updateModal(state, id, Modal.Find(query, Vector.empty, 0, options, origin = origin))
    val searchable = query.text.nonEmpty && FindPattern.compile(query.text, options).isRight
    if !searchable then ReducerResult.noEffects(clearActiveFindState(queryState))
    else if !state.persisted.config.editorConfig.find.liveSearch then ReducerResult.noEffects(queryState)
    else
      (for
        bufferId <- activeBufferId(queryState)
        buffer   <- queryState.persisted.buffers.get(bufferId)
      yield ReducerResult(
        queryState,
        List(FindSearchPurpose.Preview, FindSearchPurpose.Seed).map(purpose =>
          AppEffect.Workflow(
            WorkflowEffect.RefreshFind(searchRequest(id, bufferId, buffer, query.text, options, purpose))
          )
        )
      )).getOrElse(ReducerResult.noEffects(queryState))

  private def searchRequest(
    id: SurfaceId,
    bufferId: BufferId,
    buffer: Buffer,
    query: String,
    options: FindOptions,
    purpose: FindSearchPurpose
  ): FindSearchRequest =
    val caret   = buffer.editing.cursors.head.position
    val content = buffer.document.content
    FindSearchRequest(
      id,
      bufferId,
      query,
      content,
      options,
      content.lineColumnToOffset(caret.line, caret.column),
      purpose
    )

  /** Selects `results(requestedIndex)` in the modal and the buffer, moving the caret onto it. */
  private def selected(
    state: AppState,
    id: SurfaceId,
    find: Modal.Find,
    results: Vector[FindResult],
    requestedIndex: Int
  ): AppState =
    val resultSet  = FindResultSet.normalized(find.query.text, results, requestedIndex, find.capped)
    val modalState = updateModal(state, id, modalShowing(find, resultSet))
    resultSet.selectedResult match
      case Some(target) =>
        updateActiveBuffer(modalState)(
          _.copy(
            editing = EditingState(List(CursorPosition(target.line, target.column))),
            findState = Some(FindState.fromResultSet(resultSet, find.options))
          )
        )
      case None => clearActiveFindState(modalState)

  /** As [[selected]], leaving the caret where it is. */
  private def synced(
    state: AppState,
    id: SurfaceId,
    find: Modal.Find,
    results: Vector[FindResult],
    requestedIndex: Int
  ): AppState =
    val resultSet  = FindResultSet.normalized(find.query.text, results, requestedIndex, find.capped)
    val modalState = updateModal(state, id, modalShowing(find, resultSet))
    if resultSet.results.isEmpty then clearActiveFindState(modalState)
    else updateActiveBuffer(modalState)(_.copy(findState = Some(FindState.fromResultSet(resultSet, find.options))))

  // `new`, since an enum case's `apply` and `copy` widen to `Modal`.
  private def withCapped(find: Modal.Find, capped: Boolean): Modal.Find =
    new Modal.Find(find.query, find.results, find.currentIndex, find.options, capped, find.preview, find.origin)

  private def withPreview(find: Modal.Find, preview: Option[FindResult]): Modal.Find =
    new Modal.Find(find.query, find.results, find.currentIndex, find.options, find.capped, preview, find.origin)

  private def modalShowing(find: Modal.Find, resultSet: FindResultSet): Modal =
    find.copy(results = resultSet.results, currentIndex = resultSet.currentIndex, capped = resultSet.capped)

  private def updateActiveBuffer(state: AppState)(f: Buffer => Buffer): AppState =
    (for
      bufferId <- activeBufferId(state)
      buffer   <- state.persisted.buffers.get(bufferId)
    yield state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers + (bufferId -> f(buffer)))))
      .getOrElse(state)

  private def clearActiveFindState(state: AppState): AppState =
    activeBufferId(state).map(bufferId => clearFindState(state, bufferId)).getOrElse(state)

  private def clearFindState(state: AppState, bufferId: BufferId): AppState =
    state.persisted.buffers.get(bufferId) match
      case Some(buffer) =>
        state.copy(persisted =
          state.persisted.copy(buffers = state.persisted.buffers + (bufferId -> buffer.copy(findState = None)))
        )
      case None => state

  private def activeBuffer(state: AppState): Option[Buffer] =
    activeBufferId(state).flatMap(state.persisted.buffers.get)

  private def activeBufferId(state: AppState): Option[BufferId] =
    state.persisted.layout.activeEditorPaneId.flatMap(paneId =>
      state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId)
    )
