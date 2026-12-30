package com.serenity.state.reducers

import com.serenity.document.ChapterRenumbering
import com.serenity.keystroke.events.*
import com.serenity.rope.*
import com.serenity.state.models.*
import com.serenity.state.undo.{EditGrouping, EditKind}
import com.serenity.text.{SmartPunctuation, WordStyle}

/** Character/newline/tab insertion, indent/unindent and the four deletions -- the family that mutates document content
  * directly at the cursor(s). Split out of `EditorEventReducer.reduceCursorsEditEvent` when that file grew past its
  * 600-line target.
  */
private[reducers] object EditorTextEditReducer:
  import EditorCursorMovement.*
  import EditorEditSupport.*
  import EditorCursorSupport.CursorEventContext

  def reduce(event: TextEntryEvent, ctx: CursorEventContext): ReducerResult =
    import ctx.*
    val indentation = buffer.effectiveIndentation(currentState.persisted.config.indentation)

    /** Like a plain buffer update, but `f` also reports the edits it made, so the undo boundary can record them.
      * `grouping` decides, from those edits, whether they coalesce into the run before them or are one undo step
      * (#1016, #1930).
      */
    def applyEditedBuffer(grouping: List[MultiCursorEdit] => EditGrouping)(
      f: Buffer => (Buffer, List[MultiCursorEdit])
    ): ReducerResult =
      val (updated, edits) = f(buffer)
      ReducerResult(
        Focused.replaceBuffer(currentState, updated),
        undoBoundaryEffects(buffer.id, paneId, buffer, edits, grouping(edits))
      )

    def deleteGrapheme(kind: EditKind)(withoutSelection: Buffer => Option[(Buffer, MultiCursorEdit)]): ReducerResult =
      if hasSelection then applyEditedBuffer(standalone)(deleteSelectedRanges)
      else if isMulti then
        applyEditedBuffer(deletingGrouping(kind))(
          applyMultiCursorDeletion(_, backward = kind == EditKind.DeletingBackward)
        )
      else reduceDeletion(buffer, currentState, paneId, Some(kind), withoutSelection)

    event match
      case InsertChar(char) => insertCharacter(char, ctx, applyEditedBuffer)
      case InsertText(text) => insertCommittedText(text, ctx, applyEditedBuffer)

      case TabKey =>
        if hasSelection then
          val (updated, edits) = applyLineIndent(buffer, selectionLines(buffer), indentation.indentUnit)
          ReducerResult(
            Focused.replaceBuffer(currentState, updated),
            undoBoundaryEffects(buffer.id, paneId, buffer, edits, EditGrouping.Standalone)
          )
        else if isMulti then
          applyEditedBuffer(typingGrouping(buffer))(applyMultiCursorInsertion(_, indentation.indentUnit))
        else insertAtCursor(buffer, head, indentation.indentUnit, currentState, paneId)

      case NewLine | Enter =>
        if hasSelection then applyEditedBuffer(standalone)(applyMultiSelectionReplacement(_, "\n"))
        else if isMulti then applyEditedBuffer(standalone)(applyMultiCursorInsertion(_, "\n"))
        else insertNewlineWithChapterRenumbering(buffer, head, currentState, paneId)

      case ReverseTabKey =>
        val targetLines =
          if hasSelection then selectionLines(buffer)
          else if isMulti then distinctCursorLines(buffer)
          else List(head.line)
        applyEditedBuffer(standalone)(applyLineUnindent(_, targetLines, indentation.tabSize))

      case DeleteBackward => deleteGrapheme(EditKind.DeletingBackward)(graphemeBackwardDeletion(_, head))

      case DeleteForward => deleteGrapheme(EditKind.DeletingForward)(graphemeForwardDeletion(_, head))

      case DeleteWordBackward =>
        val words = EditingContext.wordStyle(currentState, buffer)
        if hasSelection then applyEditedBuffer(standalone)(deleteSelectedRanges)
        else if isMulti then applyEditedBuffer(standalone)(applyMultiCursorWordDeletion(_, words, backward = true))
        else reduceDeletion(buffer, currentState, paneId, None, wordBackwardDeletion(_, head, words))

      case DeleteWordForward =>
        val words = EditingContext.wordStyle(currentState, buffer)
        if hasSelection then applyEditedBuffer(standalone)(deleteSelectedRanges)
        else if isMulti then applyEditedBuffer(standalone)(applyMultiCursorWordDeletion(_, words, backward = false))
        else reduceDeletion(buffer, currentState, paneId, None, wordForwardDeletion(_, head, words))

      case DeleteToLineStart => reduceRangeDeletion(ctx, lineStartDeletionRange)
      case DeleteToLineEnd   => reduceRangeDeletion(ctx, lineEndDeletionRange)

      case _ =>
        ReducerResult.noEffects(currentState)

  /** A deletion whose range is a function of each cursor's offset alone; a selection is deleted in its place. */
  private def reduceRangeDeletion(ctx: CursorEventContext, rangeAt: (Rope, Int) => Option[(Int, Int)]): ReducerResult =
    import ctx.*
    def edited(f: Buffer => (Buffer, List[MultiCursorEdit])): ReducerResult =
      val (updated, edits) = f(buffer)
      ReducerResult(
        Focused.replaceBuffer(currentState, updated),
        undoBoundaryEffects(buffer.id, paneId, buffer, edits, EditGrouping.Standalone)
      )
    if hasSelection then edited(deleteSelectedRanges)
    else if isMulti then edited(applyMultiCursorRangeDeletion(_, rangeAt))
    else
      val offset = buffer.document.content.lineColumnToOffset(head.line, head.column)
      reduceDeletion(
        buffer,
        currentState,
        paneId,
        None,
        current =>
          rangeAt(current.document.content, offset).map {
            case (start, end) =>
              deleteOffsetRange(current, start, end, start)
          }
      )

  /** All four deletions share a selection arm and differ only in the range they delete when there is none. Deletions
    * coalesce only when they delete one grapheme with no selection (`graphemeKind`): a word or a selection is a step of
    * its own.
    */
  private def reduceDeletion(
    buffer: Buffer,
    currentState: AppState,
    paneId: PaneId,
    graphemeKind: Option[EditKind],
    withoutSelection: Buffer => Option[(Buffer, MultiCursorEdit)]
  ): ReducerResult =
    ReducerResult.fromTransition(
      currentState,
      Focused.modifyBufferWithIdAndEmit(buffer.id) { current =>
        val (result, grouping) = current.primarySelection match
          case Some(selection) => (Some(deleteSelectedRange(current, selection)), EditGrouping.Standalone)
          case None =>
            (withoutSelection(current), graphemeKind.fold(EditGrouping.Standalone)(EditGrouping.deleting))
        result match
          case Some((updated, edit)) =>
            (updated, undoBoundaryEffects(buffer.id, paneId, buffer, List(edit), grouping))
          case None => (current, Nil)
      }
    )

  private def graphemeBackwardDeletion(
    buffer: Buffer,
    cursor: CursorPosition
  ): Option[(Buffer, MultiCursorEdit)] =
    val offset = buffer.document.content.lineColumnToOffset(cursor.line, cursor.column)
    backwardGraphemeDeletionRange(buffer.document.content, offset).map {
      case (start, end) =>
        val newContent = deleteOrUnchanged(buffer.document.content, start, end)
        val newCursor  = newContent.offsetToCursorPosition(start)
        val updated = buffer
          .withEditedDocument(
            newContent,
            richTextDocumentAfterEdit(buffer, start, end, ""),
            Some(ChangeSet.single(buffer.document.content.weight, start, end, ""))
          )
          .copy(
            editing = buffer.editing.withPrimary(Cursor(newCursor)),
            annotations = adjustAnnotations(
              buffer.annotations,
              buffer.document.content,
              newContent,
              List(MultiCursorEdit(0, start, end, ""))
            )
          )
        (updated, MultiCursorEdit(0, start, end, ""))
    }

  /** Forward deletion leaves the cursor where it is, so unlike the backward case it does not adjust the viewport. */
  private def graphemeForwardDeletion(buffer: Buffer, cursor: CursorPosition): Option[(Buffer, MultiCursorEdit)] =
    val offset = buffer.document.content.lineColumnToOffset(cursor.line, cursor.column)
    forwardGraphemeDeletionRange(buffer.document.content, offset).map {
      case (start, end) =>
        val newContent = deleteOrUnchanged(buffer.document.content, start, end)
        val newCursor  = newContent.offsetToCursorPosition(start)
        val updated = buffer
          .withEditedDocument(
            newContent,
            richTextDocumentAfterEdit(buffer, start, end, ""),
            Some(ChangeSet.single(buffer.document.content.weight, start, end, ""))
          )
          .copy(
            editing = buffer.editing.withPrimary(Cursor(newCursor)),
            annotations = adjustAnnotations(
              buffer.annotations,
              buffer.document.content,
              newContent,
              List(MultiCursorEdit(0, start, end, ""))
            )
          )
        (updated, MultiCursorEdit(0, start, end, ""))
    }

  private def wordBackwardDeletion(
    buffer: Buffer,
    cursor: CursorPosition,
    words: WordStyle
  ): Option[(Buffer, MultiCursorEdit)] =
    val content = buffer.document.content
    val offset  = content.lineColumnToOffset(cursor.line, cursor.column)
    val start   = words.deleteBackwardFrom(RopeCharacterSource.of(content), offset)
    Option.when(start < offset)(deleteOffsetRange(buffer, start, offset, start))

  private def wordForwardDeletion(
    buffer: Buffer,
    cursor: CursorPosition,
    words: WordStyle
  ): Option[(Buffer, MultiCursorEdit)] =
    val content = buffer.document.content
    val offset  = content.lineColumnToOffset(cursor.line, cursor.column)
    val end     = words.deleteForwardTo(RopeCharacterSource.of(content), offset)
    Option.when(offset < end)(deleteOffsetRange(buffer, offset, end, offset))

  private def deleteOffsetRange(
    buffer: Buffer,
    startOffset: Int,
    endOffset: Int,
    cursorOffset: Int
  ): (Buffer, MultiCursorEdit) =
    val newContent = deleteOrUnchanged(buffer.document.content, startOffset, endOffset)
    val newCursor  = newContent.offsetToCursorPosition(cursorOffset)
    val baseBuffer = buffer
      .withEditedDocument(
        newContent,
        richTextDocumentAfterEdit(buffer, startOffset, endOffset, ""),
        Some(ChangeSet.single(buffer.document.content.weight, startOffset, endOffset, ""))
      )
      .copy(
        editing = buffer.editing.withPrimary(Cursor(newCursor)),
        annotations = adjustAnnotations(
          buffer.annotations,
          buffer.document.content,
          newContent,
          List(MultiCursorEdit(0, startOffset, endOffset, ""))
        )
      )
    (baseBuffer, MultiCursorEdit(0, startOffset, endOffset, ""))

  /** The single-cursor, no-selection typing path only (#1442-adjacent QoL feature): the multi-cursor/selection cases
    * are rarer for the kind of quote/dash/ellipsis runs this looks at, and are left as plain insertion for now. Returns
    * how many characters before the caret the substitution replaces, and its text.
    */
  private def smartPunctuationReplacement(
    buffer: Buffer,
    cursor: CursorPosition,
    char: Char,
    currentState: AppState
  ): Option[(Int, String)] =
    if !currentState.persisted.config.languageToolsConfig.smartPunctuationEnabled then None
    else
      val content           = buffer.document.content
      val lineStart         = content.lineColumnToOffset(cursor.line, 0)
      val offset            = content.lineColumnToOffset(cursor.line, cursor.column)
      val precedingLineText = content.sliceString(lineStart, offset)
      val replacement       = SmartPunctuation.replacementFor(char, precedingLineText)
      replacement.filter(_ => smartPunctuationApplies(buffer, cursor, precedingLineText, currentState))

  /** Prose only (#1954): a literal `--` or `"` matters in code, whether that's a code buffer or Markdown's code spans
    * and fenced blocks. The fence index is built on demand, so it is consulted only once a rule has already matched.
    */
  private def smartPunctuationApplies(
    buffer: Buffer,
    cursor: CursorPosition,
    precedingLineText: String,
    currentState: AppState
  ): Boolean =
    EditingContext.bufferKind(buffer) match
      case BufferKind.Code(_)                         => false
      case BufferKind.PlainText | BufferKind.RichText => true
      case BufferKind.Markdown =>
        !SmartPunctuation.withinInlineCode(precedingLineText) && !withinFencedCode(currentState, buffer.id, cursor.line)

  private def withinFencedCode(currentState: AppState, bufferId: BufferId, line: Int): Boolean =
    currentState.markdownFenceIndex(bufferId).exists(_.rangeAt(line).isDefined)

  /** Types `char` literally as one more step of the typing run, then substitutes it as an undo step of its own, so the
    * first undo after a substitution restores the literal characters and keeps the rest of the run (#1954).
    */
  private def insertWithSmartPunctuation(
    buffer: Buffer,
    cursor: CursorPosition,
    char: Char,
    substitution: (Int, String),
    currentState: AppState,
    paneId: PaneId
  ): ReducerResult =
    val (charsToReplace, substitutedText) = substitution
    ReducerResult.fromTransition(
      currentState,
      Focused.modifyBufferWithIdAndEmit(buffer.id) { current =>
        val (literal, literalEdit)        = replaceSelectionOrInsert(current, cursor, char.toString)
        val substitutionStart             = literalEdit.start - charsToReplace
        val literalEnd                    = literalEdit.start + literalEdit.insertedText.length
        val (substituted, substituteEdit) = replaceRange(literal, substitutionStart, literalEnd, substitutedText)
        val literalStep =
          undoBoundaryEffects(buffer.id, paneId, buffer, List(literalEdit), typingGrouping(buffer)(List(literalEdit)))
        val substituteStep =
          undoBoundaryEffects(buffer.id, paneId, literal, List(substituteEdit), EditGrouping.Standalone)
        (substituted, literalStep ++ substituteStep)
      }
    )

  /** Replaces `[startOffset, endOffset)` with `insertedText` and moves the cursor to just past it. */
  private def replaceRange(
    buffer: Buffer,
    startOffset: Int,
    endOffset: Int,
    insertedText: String
  ): (Buffer, MultiCursorEdit) =
    val newContent =
      insertOrUnchanged(
        deleteOrUnchanged(buffer.document.content, startOffset, endOffset),
        startOffset,
        insertedText
      )
    val newCursor = newContent.offsetToCursorPosition(startOffset + insertedText.length)
    val edit      = MultiCursorEdit(0, startOffset, endOffset, insertedText)
    val replaced = buffer
      .withEditedDocument(
        newContent,
        richTextDocumentAfterEdit(buffer, startOffset, endOffset, insertedText),
        Some(ChangeSet.single(buffer.document.content.weight, startOffset, endOffset, insertedText))
      )
      .copy(
        editing = buffer.editing.withPrimary(Cursor(newCursor)),
        annotations = adjustAnnotations(
          buffer.annotations,
          buffer.document.content,
          newContent,
          List(edit)
        )
      )
    (replaced, edit)

  /** `NewLine`/`Enter`'s single-cursor, no-selection path: inserts the newline, then -- Markdown buffers only, and only
    * when a "Chapter <number>" heading is now out of sequence -- resequences every chapter heading's number in one more
    * edit, folded into the same undo boundary as the newline itself.
    */
  private def insertNewlineWithChapterRenumbering(
    buffer: Buffer,
    cursor: CursorPosition,
    currentState: AppState,
    paneId: PaneId
  ): ReducerResult =
    ReducerResult.fromTransition(
      currentState,
      Focused.modifyBufferWithIdAndEmit(buffer.id) { current =>
        val (afterNewline, primaryEdit) = replaceSelectionOrInsert(current, cursor, "\n")
        val newlineCursor = afterNewline.editing.cursorPositions.headOption.getOrElse(CursorPosition(0, 0))
        val newlineCursorOffset =
          afterNewline.document.content.lineColumnToOffset(newlineCursor.line, newlineCursor.column)

        val renumbers = ChapterRenumbering.pendingRenumbers(afterNewline)
        val (contentBuffer, renumberEdits) =
          if renumbers.isEmpty then (afterNewline, Nil)
          else
            val edits = renumbers.zipWithIndex.map {
              case ((start, end, text), index) => MultiCursorEdit(index, start, end, text)
            }
            applyTrackedEdits(afterNewline, List(newlineCursorOffset), edits)

        (
          contentBuffer,
          undoBoundaryEffects(buffer.id, paneId, buffer, primaryEdit :: renumberEdits, EditGrouping.Standalone)
        )
      }
    )

  private type EditApplier =
    (List[MultiCursorEdit] => EditGrouping) => (Buffer => (Buffer, List[MultiCursorEdit])) => ReducerResult

  private def insertCharacter(char: Char, ctx: CursorEventContext, applyEditedBuffer: EditApplier): ReducerResult =
    import ctx.*
    if hasSelection then applyEditedBuffer(standalone)(applyMultiSelectionReplacement(_, char.toString))
    else if isMulti then applyEditedBuffer(typingGrouping(buffer))(applyMultiCursorInsertion(_, char.toString))
    else
      smartPunctuationReplacement(buffer, head, char, currentState) match
        case Some(substitution) =>
          insertWithSmartPunctuation(buffer, head, char, substitution, currentState, paneId)
        case None =>
          insertAtCursor(buffer, head, char.toString, currentState, paneId)

  /** A lone character is typing, smart punctuation included; anything longer is committed text, which is never
    * reinterpreted.
    */
  private def insertCommittedText(
    text: String,
    ctx: CursorEventContext,
    applyEditedBuffer: EditApplier
  ): ReducerResult =
    import ctx.*
    if text.isEmpty then ReducerResult.noEffects(currentState)
    else if text.length == 1 then insertCharacter(text.charAt(0), ctx, applyEditedBuffer)
    else if hasSelection then applyEditedBuffer(standalone)(applyMultiSelectionReplacement(_, text))
    else if isMulti then applyEditedBuffer(typingGrouping(buffer))(applyMultiCursorInsertion(_, text))
    else insertAtCursor(buffer, head, text, currentState, paneId)

  private def insertAtCursor(
    buffer: Buffer,
    cursor: CursorPosition,
    text: String,
    currentState: AppState,
    paneId: PaneId
  ): ReducerResult =
    ReducerResult.fromTransition(
      currentState,
      Focused.modifyBufferWithIdAndEmit(buffer.id) { current =>
        val (replaced, edit) = replaceSelectionOrInsert(current, cursor, text)
        (replaced, undoBoundaryEffects(buffer.id, paneId, buffer, List(edit), typingGrouping(buffer)(List(edit))))
      }
    )

  private def applyMultiCursorInsertion(
    buffer: Buffer,
    insertedText: String
  ): (Buffer, List[MultiCursorEdit]) =
    val insertionOffsets =
      multiCursorEntries(buffer).map(entry => buffer.document.content.graphemeBoundaryAfterOrAt(entry.offset))
    val edits = insertionOffsets.zipWithIndex.map {
      case (offset, index) =>
        MultiCursorEdit(index, offset, offset, insertedText)
    }
    applyTrackedEdits(buffer, insertionOffsets, edits)

  private def applyMultiCursorDeletion(
    buffer: Buffer,
    backward: Boolean
  ): (Buffer, List[MultiCursorEdit]) =
    val entries = multiCursorEntries(buffer)
    val edits = entries.zipWithIndex.flatMap {
      case (entry, index) =>
        val range =
          if backward then backwardGraphemeDeletionRange(buffer.document.content, entry.offset)
          else forwardGraphemeDeletionRange(buffer.document.content, entry.offset)
        range.map { case (start, end) => MultiCursorEdit(index, start, end, "") }
    }
    applyTrackedEdits(buffer, entries.map(_.offset), edits)

  private def applyMultiCursorWordDeletion(
    buffer: Buffer,
    words: WordStyle,
    backward: Boolean
  ): (Buffer, List[MultiCursorEdit]) =
    applyMultiCursorRangeDeletion(
      buffer,
      (content, offset) =>
        val source = RopeCharacterSource.of(content)
        if backward then Some(words.deleteBackwardFrom(source, offset)).filter(_ < offset).map(_ -> offset)
        else Some(words.deleteForwardTo(source, offset)).filter(offset < _).map(offset -> _)
    )

  private def applyMultiCursorRangeDeletion(
    buffer: Buffer,
    rangeAt: (Rope, Int) => Option[(Int, Int)]
  ): (Buffer, List[MultiCursorEdit]) =
    val entries = multiCursorEntries(buffer)
    val edits = entries.zipWithIndex.flatMap {
      case (entry, index) =>
        rangeAt(buffer.document.content, entry.offset).map {
          case (start, end) => MultiCursorEdit(index, start, end, "")
        }
    }
    applyMergedDeletionEdits(buffer, entries.map(_.offset), edits)

  private def applyLineIndent(
    buffer: Buffer,
    targetLines: List[Int],
    indentUnit: String
  ): (Buffer, List[MultiCursorEdit]) =
    val targetSet = targetLines.filter(line => line >= 0 && line < buffer.document.content.lineCount).toSet

    if targetSet.isEmpty then (buffer, Nil)
    else
      val edits = targetSet.toList.sorted.zipWithIndex.map {
        case (line, index) =>
          val offset = buffer.document.content.lineColumnToOffset(line, 0)
          MultiCursorEdit(index, offset, offset, indentUnit)
      }
      val folded = foldEditsTracked(buffer, edits.sortBy(edit => (-edit.start, -edit.end))) { (content, edit) =>
        insertOrUnchanged(content, edit.start, edit.insertedText)
      }
      val (updatedContent, updatedRichTextDocument) = (folded.content, folded.richText)
      val appliedEdits                              = folded.appliedAmong(edits)
      val indentedLines                             = linesOf(buffer, appliedEdits)
      val finalCursors = buffer.editing.cursorPositions.map { cursor =>
        if indentedLines.contains(cursor.line) then cursor.copy(column = cursor.column + indentUnit.length)
        else cursor
      }.distinct
      val indented = buffer.withEditedContent(
        content = updatedContent,
        cursors = finalCursors,
        adjustedAnnotations = adjustAnnotations(
          buffer.annotations,
          buffer.document.content,
          updatedContent,
          appliedEdits
        ),
        richTextDocument = updatedRichTextDocument,
        change = Some(folded.change(buffer.document.content.weight))
      )
      (indented.clampedToContent, appliedEdits)

  private def applyLineUnindent(
    buffer: Buffer,
    targetLines: List[Int],
    tabSize: Int
  ): (Buffer, List[MultiCursorEdit]) =
    val targetSet = targetLines.filter(line => line >= 0 && line < buffer.document.content.lineCount).toSet
    val removals = targetSet.toList.sorted.map { line =>
      val (_, removed) = unindentLine(buffer.document.content.getLine(line).getOrElse(""), tabSize)
      line -> removed
    }.toMap

    if removals.values.forall(_ == 0) then (buffer, Nil)
    else
      val edits = removals.toList.sortBy(_._1).zipWithIndex.collect {
        case ((line, removed), index) if removed > 0 =>
          val start = buffer.document.content.lineColumnToOffset(line, 0)
          MultiCursorEdit(index, start, start + removed, "")
      }
      val folded = foldEditsTracked(buffer, edits.sortBy(edit => (-edit.start, -edit.end))) { (content, edit) =>
        deleteOrUnchanged(content, edit.start, edit.end)
      }
      val (updatedContent, updatedRichTextDocument) = (folded.content, folded.richText)
      val appliedEdits                              = folded.appliedAmong(edits)
      val unindentedLines                           = linesOf(buffer, appliedEdits)
      val finalCursors = buffer.editing.cursorPositions
        .map(cursor =>
          if unindentedLines.contains(cursor.line) then
            cursor.copy(column = math.max(0, cursor.column - removals.getOrElse(cursor.line, 0)))
          else cursor
        )
        .distinct
      val baseBuffer = buffer.withEditedContent(
        content = updatedContent,
        cursors = finalCursors,
        adjustedAnnotations = adjustAnnotations(
          buffer.annotations,
          buffer.document.content,
          updatedContent,
          appliedEdits
        ),
        richTextDocument = updatedRichTextDocument,
        change = Some(folded.change(buffer.document.content.weight))
      )
      (baseBuffer.clampedToContent, appliedEdits)

  private def linesOf(buffer: Buffer, edits: List[MultiCursorEdit]): Set[Int] =
    edits.map(edit => buffer.document.content.offsetToLineColumn(edit.start)._1).toSet

  private def unindentLine(lineText: String, tabSize: Int): (String, Int) =
    if lineText.startsWith("\t") then (lineText.drop(1), 1)
    else
      val spacesToRemove = lineText.take(tabSize).takeWhile(_ == ' ').length
      if spacesToRemove == 0 then (lineText, 0)
      else (lineText.drop(spacesToRemove), spacesToRemove)
