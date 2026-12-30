package com.serenity.state.manager

import cats.effect.{IO, Ref}
import com.serenity.keystroke.events.*
import com.serenity.state.models.*
import com.serenity.state.reducers.Transition
import com.serenity.text.{ProseWordMotion, TextEditing, WordStyle}
import com.serenity.ui.layout.*

/** State the event pipeline exposes for resolving a mouse event to an editor pane, buffer, and cursor position, as a
  * capability record rather than a trait -- nothing here breaks a construction-order cycle (#1389), so mockability is
  * the only reason this needs an interface at all, and a record fakes trivially without one (#1017).
  */
final private[manager] case class EditorMouseTargetingPort(
    mouseTargetCacheRef: Ref[IO, Option[MouseTargetCache]],
    authoritativeScene: AuthoritativeUiScene,
    /** The state on screen, which the pointer aims at, for the state given. `None` where that is the state itself. */
    shownFor: AppState => IO[Option[AppState]]
)

/** Resolves a mouse event's screen position to an editor pane/buffer/cursor via the shared [[MouseTargetCache]]. Every
  * other mouse-hit-testing module that needs an editor click target goes through here so the cache stays the single
  * source of truth for the prepared scene shared with rendering.
  *
  * Refreshing the cache is the only IO here; the targeting decision is [[EditorMouseTargeting.targetAt]], a pure
  * function of the cache contents.
  */
final private[manager] class EditorMouseTargeting(port: EditorMouseTargetingPort):

  /** The target in `state` of an event aimed at what is on screen (#3297). */
  def resolveMouseTarget(
    click: MouseInputEvent,
    state: AppState
  ): IO[Option[(PaneId, Buffer, CursorPosition)]] =
    port.shownFor(state).flatMap {
      case Some(shown) if shown ne state =>
        targetIn(click, shown).flatMap(aimed =>
          aimed.flatMap(EditorMouseTargeting.carriedInto(state, _)).fold(targetIn(click, state))(IO.some)
        )
      case _ => targetIn(click, state)
    }

  private def targetIn(click: MouseInputEvent, state: AppState): IO[Option[(PaneId, Buffer, CursorPosition)]] =
    state.runtime.viewportSize match
      case None => IO.pure(None)
      case Some(viewportSize) =>
        mouseTargetLayout(state, viewportSize).flatMap { cache =>
          IO.fromEither(
            EditorMouseTargeting
              .targetAt(click, state, cache)
              .left
              .map(missing => new IllegalStateException(s"missing text snapshot for pane ${missing.paneId}"))
          )
        }

  private def mouseTargetLayout(state: AppState, viewportSize: ViewportSize): IO[MouseTargetCache] =
    val key = port.authoritativeScene.layoutKeyFor(state, viewportSize)
    port.mouseTargetCacheRef.modify {
      case Some(cache) if cache.layoutKey == key =>
        val scene = port.authoritativeScene.forState(state, viewportSize)
        val next  = if cache.scene eq scene then cache else cache.copy(scene = scene)
        Some(next) -> next
      case _ =>
        val next = MouseTargetCache.fromState(state, viewportSize, port.authoritativeScene)
        Some(next) -> next
    }

private[manager] object EditorMouseTargeting:

  /** The cache holds a text snapshot for every pane that shows a buffer, so this is an invariant breach, not a miss. */
  final case class MissingTextSnapshot(paneId: PaneId)

  /** The same place in `state`, held inside the text as it is there, if the pane still shows that buffer. */
  def carriedInto(
    state: AppState,
    target: (PaneId, Buffer, CursorPosition)
  ): Option[(PaneId, Buffer, CursorPosition)] =
    val (paneId, shown, cursor) = target
    for
      pane    <- state.persisted.layout.editorPanes.get(paneId)
      current <- pane.bufferId.filter(_ == shown.id).flatMap(state.persisted.buffers.get)
    yield
      val content = current.document.content
      val line    = cursor.line.min(math.max(0, content.lineCount - 1))
      val column  = cursor.column.min(content.getLine(line).getOrElse("").length)
      (paneId, current, cursor.copy(line = line, column = column))

  def targetAt(
    event: MouseInputEvent,
    state: AppState,
    cache: MouseTargetCache
  ): Either[MissingTextSnapshot, Option[(PaneId, Buffer, CursorPosition)]] =
    cache.scene.paneLayouts.find((_, paneLayout) => paneLayout.contentRect.contains(event.col, event.row)) match
      case None => Right(None)
      case Some((paneId, paneLayout)) =>
        state.persisted.layout.editorPanes
          .get(paneId)
          .flatMap(pane => pane.bufferId.flatMap(state.persisted.buffers.get)) match
          case None => Right(None)
          case Some(buffer) =>
            cache.scene
              .textSnapshot(paneId)
              .toRight(MissingTextSnapshot(paneId))
              .map(_ =>
                cursorAt(event, state, cache, paneId, paneLayout.contentRect, buffer)
                  .map(cursor => (paneId, buffer, cursor))
              )

  /** Records the editor position under the pointer, leaving `state` untouched when it is already the hovered one. */
  def hover(target: Option[(PaneId, Buffer, CursorPosition)]): Transition[Unit] =
    val hovered = target.map((paneId, buffer, cursor) => HoveredEditorTarget(paneId, buffer.id, cursor))
    Transition.modify(state =>
      if state.runtime.pointerGesture.hoveredEditorTarget == hovered then state
      else
        state.copy(runtime =
          state.runtime.copy(pointerGesture = state.runtime.pointerGesture.copy(hoveredEditorTarget = hovered))
        )
    )

  /** Where the painted layout puts the pointer (#2971): the same query painting and assistive technology answer from,
    * on the grid the shared scene is laid out on. A terminal click carries no pixel position; its cell is its pixel on
    * that grid.
    */
  private def cursorAt(
    click: MouseInputEvent,
    state: AppState,
    cache: MouseTargetCache,
    paneId: PaneId,
    contentRect: LayoutRect,
    buffer: Buffer
  ): Option[CursorPosition] =
    val metrics = cache.cellMetrics
    val pixelX  = click.pixelX.getOrElse(metrics.toPixelX(click.col))
    val pixelY  = click.pixelY.getOrElse(metrics.toPixelY(click.row))
    TextGeometry
      .positionAt(cache.scene, paneId, pixelX, pixelY, metrics, measuresText = !state.runtime.capabilities.isCellGrid)
      .orElse(Some(unpaintedPosition(click, contentRect, buffer)))

  /** A pane whose snapshot holds no rows has nothing painted to land on, so a click takes the line and column the
    * viewport would show there rather than being dropped.
    */
  private def unpaintedPosition(click: MouseInputEvent, contentRect: LayoutRect, buffer: Buffer): CursorPosition =
    val viewport   = buffer.viewport
    val content    = buffer.document.content
    val line       = (viewport.topLine + click.row - contentRect.y).max(0).min(math.max(0, content.lineCount - 1))
    val lineLength = content.getLine(line).getOrElse("").length
    CursorPosition(line, (viewport.leftColumn + click.col - contentRect.x).max(0).min(lineLength))

  /** The word under `cursor`. Columns in `hiddenColumns` (markers the view does not draw) are not part of the word: it
    * is found among the visible characters, so it never starts or ends on a marker.
    */
  def wordSelectionAtCursor(
    buffer: Buffer,
    cursor: CursorPosition,
    words: WordStyle,
    hiddenColumns: Set[Int] = Set.empty
  ): Option[Selection] =
    if hiddenColumns.isEmpty then
      val source        = RopeCharacterSource(buffer.document.content)
      val clickedOffset = buffer.document.content.lineColumnToOffset(cursor.line, cursor.column)
      wordBounds(source, clickedOffset, words).map { (start, end) =>
        Selection(
          offsetToCursorPosition(buffer.document.content, start),
          offsetToCursorPosition(buffer.document.content, end)
        )
      }
    else visibleWordSelection(buffer.document.content.getLine(cursor.line).getOrElse(""), cursor, hiddenColumns, words)

  private def visibleWordSelection(
    line: String,
    cursor: CursorPosition,
    hidden: Set[Int],
    words: WordStyle
  ): Option[Selection] =
    val visibleColumns = line.indices.filterNot(hidden.contains).toVector
    val visible        = VisibleText(visibleColumns.map(line.charAt).mkString)
    val clicked = visibleColumns.indexWhere(_ >= cursor.column) match
      case -1    => visibleColumns.length
      case index => index
    wordBounds(visible, clicked, words).map { (start, end) =>
      Selection(
        CursorPosition(cursor.line, visibleColumns(start)),
        CursorPosition(cursor.line, visibleColumns(end - 1) + 1)
      )
    }

  /** In prose, the bare word: no punctuation on either side. In code, from the word stop before the click to the next
    * space.
    */
  private def wordBounds(
    source: TextEditing.CharacterSource,
    clickedOffset: Int,
    words: WordStyle
  ): Option[(Int, Int)] =
    if words == WordStyle.Prose then ProseWordMotion.bareWordAt(source, clickedOffset)
    else if source.length == 0 then None
    else
      val probeOffset =
        if clickedOffset >= source.length then source.length - 1
        else if source.charAt(clickedOffset).isWhitespace && clickedOffset > 0 && !source
              .charAt(clickedOffset - 1)
              .isWhitespace
        then clickedOffset - 1
        else clickedOffset
      if probeOffset < 0 || source.charAt(probeOffset).isWhitespace then None
      else
        val start = TextEditing.previousWordBoundary(source, probeOffset + 1)
        @annotation.tailrec
        def wordEndFrom(offset: Int): Int =
          if offset < source.length && !source.charAt(offset).isWhitespace then wordEndFrom(offset + 1)
          else offset
        Some((start, wordEndFrom(probeOffset)))

  def lineSelectionAtCursor(buffer: Buffer, cursor: CursorPosition): Option[Selection] =
    val lineText = buffer.document.content.getLine(cursor.line).getOrElse("")
    Some(
      Selection(
        CursorPosition(cursor.line, 0),
        CursorPosition(cursor.line, lineText.length)
      )
    )

  def rangeSelectionFromAnchor(buffer: Buffer, focus: CursorPosition): Option[Selection] =
    val anchor =
      buffer.primarySelection.map(_.anchor).orElse(buffer.editing.cursorPositions.headOption).getOrElse(focus)
    Option.when(anchor != focus)(Selection(anchor, focus))

  private def offsetToCursorPosition(content: com.serenity.rope.Rope, offset: Int): CursorPosition =
    val (line, column) = content.offsetToLineColumn(offset)
    CursorPosition(line, column)

  final private case class VisibleText(text: String) extends TextEditing.CharacterSource:
    override def length: Int =
      text.length

    override def charAt(index: Int): Char =
      text.charAt(index)

    override def identityAnchor: AnyRef =
      text

  final private case class RopeCharacterSource(content: com.serenity.rope.Rope) extends TextEditing.CharacterSource:
    override def length: Int =
      content.weight

    override def charAt(index: Int): Char =
      content.index(index).getOrElse('\u0000')
