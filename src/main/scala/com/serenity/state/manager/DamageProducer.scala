package com.serenity.state.manager

import cats.Monoid
import cats.syntax.all.*
import com.serenity.config.{AppConfig, RenderDamageGranularity}
import com.serenity.document.KeywordHighlights
import com.serenity.lsp.model.LspRange
import com.serenity.rope.{Balance, RopeDiff}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import com.serenity.ui.openings.{LineEdit, OpeningInvalidation, VirtualDropCaps}

/** Computes what a transition between two `AppState`s damaged, so the render loop doesn't have to rediscover it by
  * diffing frames -- the wake-up decision this drives is wired in by `#998` (`AppRuntime.inputEventPhase`). `#999`
  * migrated `RendererFramePlanner.planFrame`'s paint-scope decision onto this same signal, retiring its old
  * `ChromeKey`/`dirtyRowsAgainst` machinery, which is why this producer also reports dimensions `#998`'s wake-up
  * decision alone never needed -- cursor and selection movement, comment/diagnostic annotations, and language
  * reclassification -- each of those used to invalidate pixels via `Renderer`'s own retired `PaneRowKey`/
  * `PaneContentKey` structural comparison, so this producer covers them now that `planFrame` runs entirely on
  * `Damage`/`RendererFrameState` instead of that comparison. See `CursorViewport.ensureVisibleCursors`'s doc comment
  * for why per-reducer-branch emission was rejected in favour of this boundary-pass pattern.
  *
  * Buffer content damage goes through `RopeDiff`, which finds the changed offset range by walking the rope's persistent
  * tree structure rather than comparing text, so its cost tracks how much of the document an edit actually touched
  * rather than the document's size.
  *
  * Called from two funnel points: `AppRuntime.inputEventPhase` around each input event, and the commit observer
  * (`AppRuntime.wakeRenderLoopOnCommit`) for every other commit, such as the typing quiet window expiring.
  *
  * `#1000` retires `RendererFramePlanner.planFrame`'s `overlaysMayCoverPanes` stand-down in favour of
  * `fullRenderDamage`'s `uiSurfaces`/`focus` checks below, rather than reasoning about each overlay's precise pixel
  * footprint (shadow/blur bleed included) -- see that function's doc comment for why a coarse "the whole frame redraws
  * whenever an overlay changes" is both correct and enough to fix the actual reported problem (every frame redrawing
  * while any overlay is merely visible, not just while one is changing).
  */
object DamageProducer:

  def forTransition(
    before: AppState,
    after: AppState
  )(using Balance): Damage =
    val granularity = after.persisted.config.surfaceConfig.renderDamageGranularity
    val bufferDamage = after.persisted.buffers.foldLeft(Damage.Nothing: Damage) {
      case (acc, (bufferId, afterBuffer)) =>
        before.persisted.buffers.get(bufferId) match
          case None => acc
          case Some(beforeBuffer) =>
            acc |+| bufferDamageFor(
              bufferId,
              before,
              after,
              beforeBuffer,
              afterBuffer,
              granularity
            )
    }
    val damage = bufferDamage |+| compositionDamage(before, after) |+| chromeDamage(before, after) |+|
      fullRenderDamage(before, after) |+|
      paneChromeDamage(before, after) |+| statusLineDamage(before, after) |+| tabBarDamage(before, after) |+|
      wordInProgressDamage(before, after)
    // Every combine regroups all the facts it holds, so a transition that grabs no thumb does not pay for one.
    scrollbarDamage(before, after) match
      case Damage.Nothing => damage
      case grabbed        => damage |+| grabbed

  /** A word held back from its spell-check mark, or let go, is drawn differently with neither its text nor the marks
    * changed, and may sit on another row of a wrapped paragraph than the caret, whose cells alone a move repaints. The
    * cells are the word's and those of any spell mark on it, not its whole line: a word typed into a paragraph that
    * wraps into many rows changes its hold on every key.
    */
  private def wordInProgressDamage(before: AppState, after: AppState): Damage =
    val (was, now) = (WordInProgress.held(before), WordInProgress.held(after))
    if was == now then Damage.Nothing
    else
      (was.map(heldCells(before, _)).toList ++ now.map(heldCells(after, _)).toList).foldLeft(Damage.Nothing: Damage)(
        _ |+| _
      )

  private def heldCells(state: AppState, word: HeldWord): Damage =
    val marks = state.persisted.buffers
      .get(word.bufferId)
      .flatMap(buffer =>
        state.runtime.languageService.diagnosticsState.diagnostics.get(SpellChecker.diagnosticsUri(buffer))
      )
      .fold(List.empty[LspRange])(
        _.onLine(word.line)
          .filter(mark =>
            mark.range.start.line == word.line && mark.range.end.line == word.line &&
              mark.range.start.character < word.end && mark.range.end.character > word.start
          )
          .map(_.range)
      )
    marks.foldLeft(
      Damage.BufferCells(word.bufferId, word.line, word.start, Some(word.end.max(word.start + 1))): Damage
    )((damage, range) => damage |+| rangeDamage(word.bufferId, range))

  /** The pre-edit is drawn into the text, so the buffer shows differently when one begins, changes or ends (#2008) -
    * though none of its own state does. Whole-buffer, since a pre-edit can reflow the rows below it. One composed over
    * a field is drawn into that field's surface (#2349).
    */
  private def compositionDamage(before: AppState, after: AppState): Damage =
    val inDocument =
      if before.runtime.composition == after.runtime.composition then Nil
      else List(before, after).flatMap(_.runtime.composition).map(shown => Damage.BufferAll(shown.bufferId): Damage)
    val inField =
      if before.runtime.fieldPreedit == after.runtime.fieldPreedit then Nil
      else List(before, after).flatMap(_.runtime.fieldPreedit).map(shown => Damage.Surface(shown.surfaceId): Damage)
    (inDocument ++ inField).combineAll

  /** Everything about one buffer's own state that can dirty its visible rows without necessarily touching its rope
    * content -- cursor and selection movement, comment/diagnostic annotation changes, and a language reclassification
    * (which recolors every row via syntax highlighting). Each check is independent and safe to over-report: reporting a
    * row that turned out not to need repainting just costs a redundant draw, matching the bias documented on `RopeDiff`
    * and `DirtyLineDiff`.
    */
  private def bufferDamageFor(
    bufferId: BufferId,
    before: AppState,
    after: AppState,
    beforeBuffer: Buffer,
    afterBuffer: Buffer,
    granularity: RenderDamageGranularity
  )(using Balance): Damage =
    val content = contentDamage(bufferId, beforeBuffer, afterBuffer, granularity) |+|
      openingsDamage(bufferId, before, after, beforeBuffer, afterBuffer)
    content |+|
      cursorDamage(bufferId, beforeBuffer, afterBuffer, Damage.damagedLines(bufferId, content)) |+|
      selectionDamage(bufferId, beforeBuffer, afterBuffer) |+|
      findMatchDamage(bufferId, before, after) |+|
      commentDamage(bufferId, beforeBuffer, afterBuffer) |+|
      keywordHighlightDamage(bufferId, before, after) |+|
      diagnosticDamage(bufferId, before, after, beforeBuffer, afterBuffer) |+|
      languageDamage(bufferId, beforeBuffer, afterBuffer) |+|
      viewportDamage(bufferId, beforeBuffer, afterBuffer) |+|
      focusDimmingDamage(bufferId, after, beforeBuffer, afterBuffer)

  private def contentDamage(
    bufferId: BufferId,
    before: Buffer,
    after: Buffer,
    granularity: RenderDamageGranularity
  )(using Balance): Damage =
    if isSameReference(before.document.content, after.document.content) then Damage.Nothing
    else
      changedOffsetRange(before.document, after.document) match
        case None => Damage.Nothing
        case Some((start, end)) =>
          cellDamage(bufferId, after, start, end, granularity)
            .getOrElse(Damage.BufferRows(bufferId, rowsForOffsetRange(after, start, end)))

  /** A virtual drop cap is the opening's alone, so an edit that is not to the opening can still give it one or take it
    * away, and the frames alone cannot say so to a screen that shows the frame before last. The damage names the
    * paragraphs such an edit may have turned into openings or out of them; a change to the settings a buffer is laid
    * out with damages all of it. Nothing while no virtual drop caps are drawn.
    */
  private def openingsDamage(
    bufferId: BufferId,
    before: AppState,
    after: AppState,
    beforeBuffer: Buffer,
    afterBuffer: Buffer
  )(using Balance): Damage =
    val settingsBefore = beforeBuffer.effectiveOpenings(before.persisted.config.openingsConfig).layoutForm
    val settingsAfter  = afterBuffer.effectiveOpenings(after.persisted.config.openingsConfig).layoutForm
    if settingsBefore != settingsAfter then Damage.BufferAll(bufferId)
    else if !VirtualDropCaps
          .drawn(settingsAfter) || isSameReference(beforeBuffer.document.content, afterBuffer.document.content)
    then Damage.Nothing
    else
      (beforeBuffer.richText.richTextDocument, afterBuffer.richText.richTextDocument) match
        case (Some(was), Some(now)) =>
          val edit = LineEdit.between(
            beforeBuffer.document.content,
            afterBuffer.document.content,
            afterBuffer.document.changeFrom(beforeBuffer.document)
          )
          val lines = OpeningInvalidation.widenedParagraphs(was, now, edit).toSet
          if VirtualDropCaps
                .growsRows(settingsAfter) && (lines.nonEmpty || mayChangeFirstLetter(beforeBuffer, afterBuffer, edit))
          then Damage.BufferAll(bufferId)
          else if lines.isEmpty then Damage.Nothing
          else Damage.BufferRows(bufferId, lines)
        case _ => Damage.Nothing

  /** Whether an edit can change the first letter of a paragraph, or whether it has one at all: it spans lines, or
    * starts within the first character. A first row that grows to hold its letter changes height with either, which
    * moves every row below it without those rows being edited.
    */
  private def mayChangeFirstLetter(before: Buffer, after: Buffer, edit: LineEdit)(using Balance): Boolean =
    edit.oldCount > 1 || edit.newCount > 1 ||
      changedOffsetRange(before.document, after.document).forall((start, _) =>
        after.document.content.offsetToLineColumn(start)._2 <= 1
      )

  /** The range of `after`'s text that `before`'s edits replaced: taken from the change `after` recorded when it has
    * one, found by walking the two ropes otherwise (a reload, a restored session).
    */
  private def changedOffsetRange(before: Document, after: Document)(using Balance): Option[(Int, Int)] =
    after.changeFrom(before) match
      case Some(change) => change.newEnvelope
      case None         => RopeDiff.changedOffsetRange(before.content, after.content)

  /** The cells an edit confined to one buffer line changed: in a monospaced buffer under `Cells` granularity, and in
    * any buffer laid out in proportional text (`Buffer.typographyRole.usesTextFont`). `None` otherwise, and for an edit
    * across lines, so the caller names whole lines. A frame reads cells as the rows they fall on and never clips to
    * their columns, so a proportional edit that reshapes the glyphs around it is redrawn whole on its rows; the rows
    * its rewrap moves are the ones the frame's layout diff finds changed. Naming the whole line instead redraws every
    * row of a paragraph that wraps into many.
    */
  private def cellDamage(
    bufferId: BufferId,
    after: Buffer,
    start: Int,
    end: Int,
    granularity: RenderDamageGranularity
  ): Option[Damage] =
    Option
      .when(granularity == RenderDamageGranularity.Cells || after.typographyRole.usesTextFont) {
        val weight                   = after.document.content.weight
        val clampedStart             = math.max(0, math.min(start, weight))
        val lastOffset               = math.max(clampedStart, math.min(end, weight) - 1)
        val (startLine, startColumn) = after.document.content.offsetToLineColumn(clampedStart)
        val (endLine, endColumn)     = after.document.content.offsetToLineColumn(lastOffset)
        Option.when(startLine == endLine)(Damage.BufferCells(bufferId, startLine, startColumn, Some(endColumn + 1)))
      }
      .flatten

  /** The lines `[start, end)` (an exclusive offset range in `after`'s content) touches. A pure deletion reports
    * `end == start`, which still damages the one line the deletion landed on, so the last-affected offset is clamped to
    * be at least `start` rather than `end - 1` going negative relative to it.
    */
  private def rowsForOffsetRange(after: Buffer, start: Int, end: Int): Set[Int] =
    val weight         = after.document.content.weight
    val clampedStart   = math.max(0, math.min(start, weight))
    val lastOffset     = math.max(clampedStart, math.min(end, weight) - 1)
    val (startLine, _) = after.document.content.offsetToLineColumn(clampedStart)
    val (endLine, _)   = after.document.content.offsetToLineColumn(lastOffset)
    (startLine to endLine).toSet

  /** The cell under each old and new caret, not its whole line: a caret is painted on one visual row, so a move inside
    * a paragraph that wraps into many rows dirties only the rows the carets sit on. Carets on `editedLines` are left
    * out: the edit already dirties those whole lines, and a cell per caret there would only be normalised away again --
    * a cost every keystroke of a 50-cursor edit paid.
    */
  private def cursorDamage(bufferId: BufferId, before: Buffer, after: Buffer, editedLines: Set[Int]): Damage =
    if before.editing.cursorPositions == after.editing.cursorPositions then Damage.Nothing
    else
      val caretCells = (before.editing.cursorPositions ++ after.editing.cursorPositions).collect {
        case cursor if !editedLines.contains(cursor.line) =>
          Damage.BufferCells(bufferId, cursor.line, cursor.column, Some(cursor.column + 1)): Damage
      }
      Damage.Nothing |+| Damage.Combined(caretCells.toSet)

  private def selectionDamage(bufferId: BufferId, before: Buffer, after: Buffer): Damage =
    if before.allSelections == after.allSelections then Damage.Nothing
    else Damage.BufferRows(bufferId, selectionLines(before.allSelections) ++ selectionLines(after.allSelections))

  private def selectionLines(selections: List[Selection]): Set[Int] =
    selections.iterator.flatMap(selection => selection.start.line to selection.end.line).toSet

  /** The rows whose painted find matches change: matches that appeared or went, and the old and new current match. A
    * match that can span lines (a regex, or a literal holding a newline) has no row extent here to report precisely, so
    * those repaint every row.
    */
  private def findMatchDamage(bufferId: BufferId, before: AppState, after: AppState): Damage =
    val beforeFind = FindHighlights.paintedFindState(before, bufferId)
    val afterFind  = FindHighlights.paintedFindState(after, bufferId)
    if beforeFind == afterFind then Damage.Nothing
    else
      val found = beforeFind.toList ++ afterFind.toList
      if found.exists(state => state.options.regex || state.query.contains('\n')) then Damage.BufferAll(bufferId)
      else
        val beforeResults = beforeFind.fold(Set.empty[FindResult])(_.results.toSet)
        val afterResults  = afterFind.fold(Set.empty[FindResult])(_.results.toSet)
        val changed       = beforeResults.diff(afterResults) ++ afterResults.diff(beforeResults)
        val current       = found.flatMap(_.resultSet.selectedResult)
        Damage.BufferRows(bufferId, (changed ++ current).map(_.line))

  /** Keyword highlights appear and go with the notes pane, the toggle and the keyword notes rather than with any edit,
    * so a change in which terms are painted repaints the whole buffer.
    */
  private def keywordHighlightDamage(bufferId: BufferId, before: AppState, after: AppState): Damage =
    if KeywordHighlights.paintedTerms(before, bufferId) == KeywordHighlights.paintedTerms(after, bufferId) then
      Damage.Nothing
    else Damage.BufferAll(bufferId)

  private def commentDamage(bufferId: BufferId, before: Buffer, after: Buffer): Damage =
    if before.annotations.documentComments == after.annotations.documentComments then Damage.Nothing
    else
      Damage.BufferRows(
        bufferId,
        commentLines(before.annotations.documentComments) ++ commentLines(after.annotations.documentComments)
      )

  private def commentLines(comments: List[DocumentComment]): Set[Int] =
    comments.iterator.flatMap(comment => comment.start.line to comment.end.line).toSet

  /** Diagnostics live in `AppState.diagnostics`, keyed by URI rather than on the buffer itself, so this reads both
    * sides' URIs rather than assuming they match -- a save-as between `before` and `after` changes a buffer's URI, and
    * this must not silently compare the wrong two lists (or worse, the same list against itself) when that happens.
    */
  private def diagnosticDamage(
    bufferId: BufferId,
    before: AppState,
    after: AppState,
    beforeBuffer: Buffer,
    afterBuffer: Buffer
  ): Damage =
    val beforeDiagnostics =
      before.runtime.languageService.diagnosticsState.diagnostics.getOrElse(
        SpellChecker.diagnosticsUri(beforeBuffer),
        LineDiagnostics.empty
      )
    val afterUri = SpellChecker.diagnosticsUri(afterBuffer)
    val afterDiagnostics =
      after.runtime.languageService.diagnosticsState.diagnostics.getOrElse(afterUri, LineDiagnostics.empty)
    val move = after.runtime.languageService.diagnosticsState.lastMoves
      .get(afterUri)
      .filter(known => (known.before eq beforeDiagnostics) && (known.after eq afterDiagnostics))
    // An edit's carry names the marks it reshaped; one that only moved with its text draws where it did against that
    // text, which the frame's layout diff already repaints wherever that text moved. An edit that moved the marks below
    // it by a line names every line from there down (#3182): a row there can look as it did on an older image while
    // holding another line's marks.
    // Without a carry of its own -- a publish, or a publish and an edit in one transition -- the marks that came or went
    // are what is drawn differently; a mark that stayed stays drawn, and the text an edit moved is the layout diff's.
    // Past a screenful of them, cells buy nothing a row would not, and each later combine would regroup them all.
    def rangesDamage(ranges: Iterable[LspRange]): Damage =
      if ranges.sizeIs > afterBuffer.viewport.visibleLines then
        Damage.BufferRows(bufferId, ranges.iterator.flatMap(range => range.start.line to range.end.line).toSet)
      else Monoid[Damage].combineAll(ranges.iterator.map(rangeDamage(bufferId, _)))
    val reshaped = move match
      case Some(known) =>
        known.retouched.fold(if known.lines.isEmpty then Damage.Nothing else Damage.BufferRows(bufferId, known.lines))(
          rangesDamage
        )
      case None =>
        AnnotationLineIndex
          .changedDiagnosticsOrLines(beforeDiagnostics, afterDiagnostics, afterBuffer.viewport.visibleLines)
          .fold(
            lines => if lines.isEmpty then Damage.Nothing else Damage.BufferRows(bufferId, lines),
            changed => rangesDamage(changed.map(_.range))
          )
    move.flatMap(_.shiftedFrom).fold(reshaped)(line => reshaped |+| Damage.BufferRowsFrom(bufferId, line))

  private def rangeDamage(bufferId: BufferId, range: LspRange): Damage =
    if range.start.line == range.end.line then
      Damage.BufferCells(
        bufferId,
        range.start.line,
        range.start.character,
        Some(range.end.character.max(range.start.character + 1))
      )
    else Damage.BufferRows(bufferId, (range.start.line to range.end.line).toSet)

  /** A language reclassification changes every row's syntax highlighting, not just the rows an edit touched, so this
    * reports every row rather than trying to reason about which rows actually recolor.
    */
  private def languageDamage(bufferId: BufferId, before: Buffer, after: Buffer): Damage =
    if before.document.language == after.document.language then Damage.Nothing
    else Damage.BufferAll(bufferId)

  /** Scrolling shifts which buffer line each visual row shows without changing any row's own pixels, so a renderer that
    * matches rows by identity can move them instead of redrawing them: [[Damage.BufferScrolled]], one fact whatever the
    * buffer's size. Any other viewport change (a resize, a horizontal scroll) re-lays every row out, which is
    * [[Damage.BufferAll]]. `placement` says only whether a typed key's caret still has to place the viewport, which
    * nothing painted depends on.
    */
  private def viewportDamage(bufferId: BufferId, before: Buffer, after: Buffer): Damage =
    val (was, now) = (before.viewport, after.viewport)
    if was == now then Damage.Nothing
    else if was.copy(topLine = now.topLine, topVisualLine = now.topVisualLine, placement = now.placement) != now then
      Damage.BufferAll(bufferId)
    else if was.topLine == now.topLine && was.topVisualLine == now.topVisualLine then Damage.Nothing
    else Damage.BufferScrolled(bufferId)

  /** `RendererPaneContent.focusedTextBodyLines` dims every row outside the active paragraph/markdown-block around the
    * cursor. Moving the cursor within the same block changes nothing this needs to report beyond what [[cursorDamage]]
    * already covers, but crossing into a different block flips the dimmed state of every row in the old block that
    * isn't also in the new one (and vice versa) -- a much wider set than just the old and new cursor row, so this has
    * to be computed via [[FocusedTextBody]] (shared with `Renderer` so the two can never disagree) rather than derived
    * from the cursor move alone. Toggling the feature itself is a config change, already caught by [[chromeDamage]]'s
    * blanket `Everything`, so this only has to reason about the range shifting while the feature stays enabled.
    */
  private def focusDimmingDamage(
    bufferId: BufferId,
    after: AppState,
    beforeBuffer: Buffer,
    afterBuffer: Buffer
  ): Damage =
    if !after.persisted.config.surfaceConfig.focusedTextBodyEnabled then Damage.Nothing
    else
      val beforeRange =
        FocusedTextBody.activeRange(beforeBuffer, beforeBuffer.editing.cursorPositions.headOption.map(_.line))
      val afterRange =
        FocusedTextBody.activeRange(afterBuffer, afterBuffer.editing.cursorPositions.headOption.map(_.line))
      if beforeRange == afterRange then Damage.Nothing
      else
        (beforeRange, afterRange) match
          case (Some(beforeRows), Some(afterRows)) =>
            val (beforeLines, afterLines) = (beforeRows.toSet, afterRows.toSet)
            Damage.BufferRows(bufferId, beforeLines.diff(afterLines) ++ afterLines.diff(beforeLines))
          // No active range dims nothing, so moving to or from one flips every line outside the other side's range.
          case _ => Damage.BufferAll(bufferId)

  /** The theme, or *any* config change, forces a full repaint. Config covers far more than the syntax-highlighting
    * toggle this used to check individually -- word wrap, fonts, margins, blur radius, and dozens of other fields this
    * producer has no per-field model for, each of which can reshape or recolor pane content in ways a narrower check
    * would silently miss. `Renderer`'s retired `ChromeKey`/`PaneContentKey` machinery caught all of these the same
    * blunt way, via `ReferenceIdentity(state.config)`; a structural comparison here gives the same safety without
    * having to enumerate what every field does to a rendered frame.
    */
  private def chromeDamage(before: AppState, after: AppState): Damage =
    if before.persisted.theme != after.persisted.theme || before.runtime.summons != after.runtime.summons ||
        !(before.persisted.config == after.persisted.config || statusRowOnly(
          before.persisted.config,
          after.persisted.config
        ))
    then Damage.Everything
    else Damage.Nothing

  /** Which segments the pinned status row shows, and the word goal one of them reports against, change nothing but that
    * row's text, which [[gutterDamage]] already compares. Anything else about the status line -- placement, colors, or
    * the row stopping being pinned, which moves the layout -- is not this.
    */
  private def statusRowOnly(before: AppConfig, after: AppConfig): Boolean =
    before.statusLine.isPinned && after.statusLine.isPinned &&
      after.withStatusLineSegments(before.statusLine.segments).withWordGoal(before.documentConfig.wordGoal) == before

  /** Transitions that touch every visible glyph rather than any one buffer's rows.
    *
    * `uiSurfaces` changing covers a floating, pinned, modal or expanded surface appearing, moving, resizing or changing
    * content -- `Renderer`'s retired `overlaysMayCoverPanes` stand-down disabled row reuse outright whenever any such
    * surface was merely visible, because those layers draw shadows, blur and translucency that reach outside the
    * rectangles the scene reports. Reporting `Everything` only when this actually changes keeps that same safety (a
    * redraw whenever the overlay itself changes, wiping out any stale bleed) while letting ordinary content edits
    * elsewhere -- typing with the command runner open -- report their own precise row damage instead, which is the
    * whole point of `#1000`. `pinnedSurfaces` is a filtered/reordered projection of `uiSurfaces` (plus `layout`,
    * already covered by `paneChromeDamage`), so it needs no separate check. `focus` changing can retarget which
    * below-cursor surface `OverlayStackLayout.orderedBelowCursorSurfaces` selects, which above-cursor surface
    * collapses, or a panel's dim/active tint, without `uiSurfaces` itself changing (tabbing between two already-open
    * floating panels).
    *
    * [[uiSurfacesDamage]] carves out one narrower case: a transition that changes only the one surface identified by
    * some `SurfaceId`, whose presentation is the same kind (`Modal`/`Docked`/`Floating`) on both sides, and nothing
    * else about `uiSurfaces`, reports `Damage.Surface` scoped to that surface instead of `Everything` (#1100 stage 2
    * for the modal only; stage 3 extends it to docked/floating panels). This is safe for every presentation kind
    * because no panel reads back the pixels behind it: a panel is painted whole from its own state, and a frame leaves
    * one alone only when the pixels it paints onto are recorded as holding that same content (`PanelReuse.kept`).
    */
  private def fullRenderDamage(before: AppState, after: AppState): Damage =
    if before.runtime.chapterGhostsVisible != after.runtime.chapterGhostsVisible ||
        before.persisted.focus != after.persisted.focus
    then Damage.Everything
    else
      val uiSurfacesChanged = before.runtime.uiSurfaces != after.runtime.uiSurfaces
      val modalStackChanged = before.runtime.modalStack != after.runtime.modalStack
      // The single-target narrow-damage carve-out only holds when exactly one domain changed in isolation -- the same
      // conservative rule `singleSurfaceOnlyContentChange` already applies within uiSurfaces itself. uiSurfaces and
      // modalStack changing in the same transition is exactly the "more than one thing changed" case that rules out,
      // so it reports Everything rather than naively combining two independently-narrow damages.
      (uiSurfacesChanged, modalStackChanged) match
        case (false, false) => Damage.Nothing
        case (true, false)  => uiSurfacesDamage(before, after)
        case (false, true)  => modalStackDamage(before, after)
        case (true, true)   => Damage.Everything

  /** `runtime.modalStack` (#814) lives outside `uiSurfaces`, so [[uiSurfacesDamage]] cannot see it change -- and unlike
    * every other surface transition, opening a second blocking dialog on top of an already-open one leaves
    * `persisted.focus` at `Focus.Modal` on both sides (it has no payload to distinguish which dialog), so the
    * `focus != focus` early-exit above cannot catch it either. This is that transition's own signal.
    */
  private def modalStackDamage(before: AppState, after: AppState): Damage =
    if before.runtime.modalStack == after.runtime.modalStack then Damage.Nothing
    else
      singleModalOnlyContentChange(before, after) match
        case Some(dialogId) => Damage.Surface(dialogId)
        case None           => Damage.Everything

  /** `Some(id)` when the modal stack differs only in the `modal` payload of the one dialog identified by `id` -- same
    * dialogs, same order, nothing opened or closed alongside it. Any broader difference reports `None`.
    */
  private def singleModalOnlyContentChange(before: AppState, after: AppState): Option[SurfaceId] =
    if before.runtime.modalStack.map(_.id) != after.runtime.modalStack.map(_.id) then None
    else
      val beforeById = before.runtime.modalStack.map(dialog => dialog.id -> dialog).toMap
      val afterById  = after.runtime.modalStack.map(dialog => dialog.id -> dialog).toMap
      beforeById.keySet.filter(id => beforeById(id) != afterById(id)).toList match
        case List(onlyChangedId) => Some(onlyChangedId)
        case _                   => None

  private def uiSurfacesDamage(before: AppState, after: AppState): Damage =
    if before.runtime.uiSurfaces == after.runtime.uiSurfaces then Damage.Nothing
    else
      singleSurfaceOnlyContentChange(before, after) match
        case Some(surfaceId) => Damage.Surface(surfaceId)
        case None            => Damage.Everything

  /** The floating status row is a *derived* surface (`AppState.floatingStatusLineSurface`), synthesized per frame
    * rather than stored in `runtime.uiSurfaces`, so the generic surface-list comparison never sees it change.
    */
  private def statusLineDamage(before: AppState, after: AppState): Damage =
    if before.floatingStatusLineSurface == after.floatingStatusLineSurface then Damage.Nothing
    else Damage.Surface(UiSurface.StatusLineSurfaceId)

  /** The tab strip is derived too (`AppState.tabBarSurface`), and shows each buffer's title and dirty glyph -- the same
    * facts a pane header shows, so it changes on the keystroke that raises [[Damage.PaneChrome]]. A strip shown on both
    * sides stays inside its own rect, so its change is scoped to the strip. The tab under the pointer is not part of
    * the strip's content, but it decides which inactive tab shows its close box, so a change of it damages the strip
    * too. Only a strip shown on both sides is compared: one appearing or going away is left to whatever reported it
    * before.
    */
  private def tabBarDamage(before: AppState, after: AppState): Damage =
    val hoverChanged = before.runtime.pointerGesture.hoveredTab != after.runtime.pointerGesture.hoveredTab
    (before.tabBarSurface, after.tabBarSurface) match
      case (Some(beforeStrip), Some(afterStrip)) if beforeStrip != afterStrip || hoverChanged =>
        Damage.Surface(UiSurface.TabBarSurfaceId)
      case _ => Damage.Nothing

  /** A held thumb is painted differently, and nothing in the buffer says so. The thumb's position needs no fact here:
    * scrolling and editing already report their damage, and the renderer finds the bar moved from its own geometry.
    */
  private def scrollbarDamage(before: AppState, after: AppState): Damage =
    val (was, now) = (before.runtime.pointerGesture.scrollbarGrab, after.runtime.pointerGesture.scrollbarGrab)
    if was == now then Damage.Nothing
    else
      (was.toList ++ now.toList).foldLeft(Damage.Nothing: Damage)((acc, grab) => acc |+| Damage.Scrollbar(grab.paneId))

  /** Whether `before`/`after` present the same *kind* of [[SurfacePresentation]] (ignoring the fields a non-marker kind
    * carries, e.g. a `Floating` surface's anchor/placement) -- the presentation-stability half of
    * [[singleSurfaceOnlyContentChange]]'s carve-out.
    */
  private def samePresentationKind(before: SurfacePresentation, after: SurfacePresentation): Boolean =
    (before, after) match
      case (SurfacePresentation.Docked, SurfacePresentation.Docked)           => true
      case (_: SurfacePresentation.Floating, _: SurfacePresentation.Floating) => true
      case _                                                                  => false

  /** `Some(id)` when `uiSurfaces` differs only in the fields of the one surface identified by `id`, and that surface
    * presents as the same [[SurfacePresentation]] kind on both sides of the transition -- i.e. it didn't appear,
    * disappear, or change which kind of layer it belongs to, and no other surface changed alongside it. Any broader
    * difference (a surface added/removed, more than one surface changed, or the changed surface's presentation kind
    * differs before/after) reports `None`, which [[uiSurfacesDamage]] then treats the same blunt way as before this
    * carve-out existed.
    */
  private def singleSurfaceOnlyContentChange(before: AppState, after: AppState): Option[SurfaceId] =
    val beforeById = before.runtime.uiSurfaces.map(surface => surface.id -> surface).toMap
    val afterById  = after.runtime.uiSurfaces.map(surface => surface.id -> surface).toMap
    if beforeById.keySet != afterById.keySet then None
    else
      beforeById.keySet.filter(id => beforeById(id) != afterById(id)).toList match
        case List(onlyChangedId) =>
          Option.when(
            samePresentationKind(beforeById(onlyChangedId).presentation, afterById(onlyChangedId).presentation)
          )(onlyChangedId)
        case _ => None

  /** Pane headers, gutter text and line numbers -- the renderer's retired `ChromeKey`'s
    * `layout`/`gutterText`/`lineNumberRows`/ `headers` fields, keyed by `PaneId` rather than `BufferId`. `state.layout`
    * keeps the same object reference across any transition that doesn't touch pane structure or the active pane
    * (Scala's `.copy` only allocates a new object for the field actually changed), so a reference check here is both
    * cheap and an exact match for what `ChromeKey`'s own `ReferenceIdentity(state.layout)` already invalidates on today
    * -- reported as `Everything` since a changed active pane or pane structure affects the gutter, every pane's header,
    * and line numbers all at once, and figuring out a narrower blast radius from `AppState` alone would just re-derive
    * what `Renderer`'s layout engine computes.
    */
  private def paneChromeDamage(before: AppState, after: AppState): Damage =
    if before.persisted.layout ne after.persisted.layout then Damage.Everything
    else paneHeaderDamage(before, after) |+| gutterDamage(before, after)

  /** A pane's header shows the active highlight, the buffer's filename and its dirty indicator -- exactly the four
    * inputs the renderer's retired `chromeKeyFor`'s `headers` field reads. `activeEditorPaneId` can't differ here (the
    * layout reference is unchanged, see [[paneChromeDamage]]), so only title/dirty/buffer-identity ever trip this.
    */
  private def paneHeaderDamage(before: AppState, after: AppState): Damage =
    after.persisted.layout.orderedPaneIds.foldLeft(Damage.Nothing: Damage) { (acc, paneId) =>
      if headerInputs(before, paneId) == headerInputs(after, paneId) then acc
      else acc |+| Damage.PaneChrome(paneId)
    }

  private def headerInputs(state: AppState, paneId: PaneId) =
    state.persisted.layout.editorPanes.get(paneId).map { pane =>
      val buffer = pane.bufferId.flatMap(state.persisted.buffers.get)
      (
        buffer.flatMap(_.document.filePath).flatMap(path => Option(path.getFileName)).map(_.toString),
        buffer.exists(_.document.isDirty),
        buffer.map(_.id.value)
      )
    }

  /** The pinned status row (`RendererGutter.renderGutter`) shows `statusLineText`, so that text changing is exactly
    * when it needs repainting -- a caret move with no position segment configured, or a scroll, leaves it alone. Line
    * numbers are not part of it: they repaint with their own rows, which the active buffer's row damage already names.
    */
  private def gutterDamage(before: AppState, after: AppState): Damage =
    if statusRowInputs(before) == statusRowInputs(after) then Damage.Nothing else Damage.Chrome

  private def statusRowInputs(state: AppState): Option[(Option[String], Boolean)] =
    Option.when(state.chrome.statusLine.isPinned)((state.statusLineText, state.activeBuffer.isDefined))

  private def isSameReference(a: AnyRef, b: AnyRef): Boolean = a eq b
