package com.serenity.state.reducers

import com.serenity.command.RichTextIntent
import com.serenity.richtext.*
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import com.serenity.state.undo.{BufferSnapshot, EditGrouping, HistoryEntry}

/** What a rich-text command does, given the kind of buffer it would format. */
enum RichTextRoute:
  case Apply
  case AskToConvert(prompt: ConfirmPrompt)
  case Refuse(reason: String)

/** Rich-text formatting commands (marks, font, color, paragraph role/alignment) applied to the active editor selection,
  * materializing a plain-text buffer's `RichTextDocument` on first use.
  */
object RichTextReducer:

  /** The size an un-sized (body) run is treated as when a relative font-size adjust has no explicit size to start from.
    */
  val DefaultBodyFontSize: Float = 12.0f

  /** An untitled buffer has no format yet, so it takes formatting without asking; Save As warns if its chosen format
    * would drop it. A plain-text file can't store formatting, so converting one is asked first.
    */
  def route(intent: RichTextIntent, state: AppState): RichTextRoute =
    intent match
      case RichTextIntent.ReformatHeadingsIn(bufferId) =>
        state.persisted.buffers
          .get(bufferId)
          .fold(RichTextRoute.Refuse("That document is no longer open."))(routeFor(RichTextIntent.ReformatHeadings, _))
      case RichTextIntent.ReformatHeadingProperties(bufferId, _, _, _) =>
        state.persisted.buffers
          .get(bufferId)
          .fold(RichTextRoute.Refuse("That document is no longer open."))(routeFor(RichTextIntent.ReformatHeadings, _))
      case _ => activeEditorBuffer(state).fold(RichTextRoute.Apply)(routeFor(intent, _))

  private def routeFor(intent: RichTextIntent, buffer: Buffer): RichTextRoute =
    EditingContext.bufferKind(buffer) match
      case BufferKind.Code(_) => RichTextRoute.Refuse("Formatting isn't available in code files.")
      case BufferKind.PlainText if intent == RichTextIntent.ReformatHeadings =>
        RichTextRoute.Refuse("Plain-text files have no headings.")
      case BufferKind.PlainText =>
        (intent, buffer.document.filePath) match
          case (RichTextIntent.ConvertToRichText(_), _) | (_, None) => RichTextRoute.Apply
          case (_, Some(path)) =>
            val label = Option(path.getFileName).fold(path.toString)(_.toString)
            RichTextRoute.AskToConvert(ConfirmPrompt.convertToRichText(label, intent))
      case BufferKind.Markdown =>
        MarkdownFormattingReducer.syntaxFor(intent).fold(RichTextRoute.Refuse(_), _ => RichTextRoute.Apply)
      case BufferKind.RichText => RichTextRoute.Apply

  /** A Markdown file is formatted by editing its source (see [[MarkdownFormattingReducer]]); every other buffer through
    * its rich-text document.
    */
  def reduce(intent: RichTextIntent, state: AppState): ReducerResult =
    intent match
      case RichTextIntent.ReformatHeadingsIn(bufferId) =>
        val shown = EditorState.switchToBuffer(state, bufferId)
        withUndoBoundary(shown, reformatHeadings(shown, wholeDocument = true))
      case properties: RichTextIntent.ReformatHeadingProperties =>
        val shown = EditorState.switchToBuffer(state, properties.bufferId)
        withUndoBoundary(shown, reformatHeadingProperties(shown, properties))
      case _ =>
        activeMarkdownBuffer(state) match
          case Some((paneId, buffer)) => MarkdownFormattingReducer.reduce(intent, state, paneId, buffer)
          case None                   => withUndoBoundary(state, reduceRichText(intent, state))

  /** Drops the buffer's rich-text document, so it goes back to plain text and what is on screen is what a plain-text
    * save writes.
    */
  def withoutFormatting(bufferId: BufferId, state: AppState): AppState =
    state.persisted.buffers.get(bufferId).fold(state) { buffer =>
      state.copy(persisted =
        state.persisted
          .copy(buffers = state.persisted.buffers.updated(bufferId, buffer.copy(richText = RichTextState())))
      )
    }

  /** Formatting is undone like any other edit (#1935): a change to the active buffer's rich-text document records the
    * buffer as it stood before. A change to the pending insertion style alone is not a step of its own.
    */
  private def withUndoBoundary(before: AppState, after: AppState): ReducerResult =
    ReducerResult(after, formattingUndoBoundary(before, after).toList)

  private def formattingUndoBoundary(before: AppState, after: AppState): Option[AppEffect] =
    for
      paneId <- before.persisted.layout.activeEditorPaneId
      buffer <- activeEditorBuffer(before)
      edited <- after.persisted.buffers.get(buffer.id)
      if formattingChanged(buffer, edited)
      entry = HistoryEntry.BufferEdit(buffer.id, paneId, BufferSnapshot.fromBuffer(buffer))
    yield AppEffect.Undo(UndoEffect.RecordBoundary(entry, EditGrouping.Standalone))

  // By identity: an unchanged command hands the very same document back, and comparing two documents by value would
  // walk every paragraph of a long one on every formatting command.
  private def formattingChanged(before: Buffer, after: Buffer): Boolean =
    (before.richText.richTextDocument, after.richText.richTextDocument) match
      case (Some(previous), Some(next)) => previous ne next
      case (previous, next)             => previous.isDefined != next.isDefined

  private def activeMarkdownBuffer(state: AppState): Option[(PaneId, Buffer)] =
    for
      paneId <- state.persisted.layout.activeEditorPaneId
      buffer <- activeEditorBuffer(state)
      if EditingContext.bufferKind(buffer) == BufferKind.Markdown
    yield (paneId, buffer)

  private def reduceRichText(intent: RichTextIntent, state: AppState): AppState =
    intent match
      case RichTextIntent.ConvertToRichText(andThen) =>
        val converted = convert(state)
        andThen.fold(converted)(reduceRichText(_, converted))
      case RichTextIntent.ToggleRichTextMark(mark) =>
        toggleMark(state, mark)
      case RichTextIntent.SetRichTextFontFamily(family) =>
        updateInlineStyles(state)((document, range) => document.setFontFamily(range, family))
      case RichTextIntent.SetRichTextFontSize(size) =>
        updateInlineStyles(state)((document, range) => document.setFontSize(range, size))
      case RichTextIntent.AdjustRichTextFontSize(deltaPt) =>
        updateInlineStyles(state)((document, range) => document.adjustFontSize(range, deltaPt, DefaultBodyFontSize))
      case RichTextIntent.SetRichTextColor(color) =>
        updateInlineStyles(state)((document, range) => document.setColor(range, color))
      case RichTextIntent.SetRichTextParagraphRole(role) =>
        updateParagraphs(state)((document, range) => document.setParagraphRole(range, role))
      case RichTextIntent.SetRichTextParagraphAlignment(alignment) =>
        updateParagraphs(state)((document, range) => document.setParagraphAlignment(range, alignment))
      case RichTextIntent.ReformatHeadings =>
        reformatHeadings(state, wholeDocument = false)
      case RichTextIntent.ReformatHeadingsIn(_) =>
        reformatHeadings(state, wholeDocument = true)
      case properties: RichTextIntent.ReformatHeadingProperties =>
        reformatHeadingProperties(state, properties)

  /** The headings of the active buffer: those of the selection, or of the whole document when nothing is selected or
    * `wholeDocument` says so.
    */
  private def reformatHeadings(state: AppState, wholeDocument: Boolean): AppState =
    activeEditorBuffer(state).fold(state) { buffer =>
      val result = reformattedHeadings(buffer, wholeDocument)
      if result.report.isEmpty then state
      else
        withEditedBuffer(
          state,
          buffer,
          buffer.richText.withSyncedDocument(Some(result.document), buffer.document.contentVersion)
        )
    }

  private def reformatHeadingProperties(state: AppState, intent: RichTextIntent.ReformatHeadingProperties): AppState =
    state.persisted.buffers.get(intent.bufferId).fold(state) { buffer =>
      val result = headingPropertiesResult(buffer, intent)
      if result.report.isEmpty then state
      else
        withEditedBuffer(
          state,
          buffer,
          buffer.richText.withSyncedDocument(Some(result.document), buffer.document.contentVersion)
        )
    }

  private def headingPropertiesResult(
    buffer: Buffer,
    intent: RichTextIntent.ReformatHeadingProperties
  ): HeadingReformat.Result =
    currentDocument(buffer).reformatHeadings(intent.scope, intent.levels, intent.properties)

  /** What `intent`, a reformatting of headings, does to them, so a caller can say so before it applies. */
  def headingReformatReport(intent: RichTextIntent, state: AppState): HeadingReformat.Report =
    intent match
      case properties: RichTextIntent.ReformatHeadingProperties =>
        state.persisted.buffers
          .get(properties.bufferId)
          .fold(HeadingReformat.Report.none)(headingPropertiesResult(_, properties).report)
      case _ =>
        val target = intent match
          case RichTextIntent.ReformatHeadingsIn(bufferId) => state.persisted.buffers.get(bufferId).map(_ -> true)
          case _                                           => activeEditorBuffer(state).map(_ -> false)
        target.fold(HeadingReformat.Report.none)((buffer, wholeDocument) =>
          reformattedHeadings(buffer, wholeDocument).report
        )

  private def reformattedHeadings(buffer: Buffer, wholeDocument: Boolean): HeadingReformat.Result =
    val start = HeadingReformat.Result(currentDocument(buffer), HeadingReformat.Report.none)
    (if wholeDocument then Nil else selectionRanges(buffer)) match
      case Nil => start.document.reformatHeadings()
      case ranges =>
        ranges.foldLeft(start) { (result, range) =>
          val next = result.document.reformatHeadings(Some(range))
          HeadingReformat.Result(
            next.document,
            HeadingReformat.Report(
              result.report.headings + next.report.headings,
              result.report.attributes + next.report.attributes
            )
          )
        }

  private def convert(state: AppState): AppState =
    activeEditorBuffer(state).fold(state) { buffer =>
      val converted =
        buffer.richText.withSyncedDocument(Some(currentDocument(buffer)), buffer.document.contentVersion)
      state.copy(persisted =
        state.persisted.copy(buffers = state.persisted.buffers.updated(buffer.id, buffer.copy(richText = converted)))
      )
    }

  private def toggleMark(state: AppState, mark: InlineMark): AppState =
    activeEditorBuffer(state) match
      case Some(buffer) =>
        val ranges       = selectionRanges(buffer)
        val baseDocument = currentDocument(buffer)
        val insertionStyle =
          if ranges.isEmpty then
            buffer.richText.insertionRichTextStyle.getOrElse(RichTextStyle.empty) match
              case style if style.marks.contains(mark) => style.withoutMark(mark)
              case style                               => style.withMark(mark)
          else RichTextStyle.empty
        val updatedDocument =
          if ranges.isEmpty then baseDocument
          else ranges.foldLeft(baseDocument)((document, range) => document.toggleMark(range, mark)).normalized
        withEditedBuffer(
          state,
          buffer,
          buffer.richText
            .withSyncedDocument(Some(updatedDocument), buffer.document.contentVersion)
            .copy(insertionRichTextStyle = Some(insertionStyle))
        )
      case None =>
        state

  private def updateInlineStyles(state: AppState)(
    update: (RichTextDocument, RichTextRange) => RichTextDocument
  ): AppState =
    updateDocument(state, selectionRanges)(update)

  private def updateParagraphs(state: AppState)(
    update: (RichTextDocument, RichTextRange) => RichTextDocument
  ): AppState =
    updateDocument(state, paragraphRanges)(update)

  private def updateDocument(state: AppState, rangesOf: Buffer => List[RichTextRange])(
    update: (RichTextDocument, RichTextRange) => RichTextDocument
  ): AppState =
    activeEditorBuffer(state) match
      case Some(buffer) =>
        val ranges = rangesOf(buffer)
        if ranges.isEmpty then state
        else
          val baseDocument    = currentDocument(buffer)
          val updatedDocument = ranges.foldLeft(baseDocument)(update).normalized
          if updatedDocument == baseDocument.normalized then state
          else
            withEditedBuffer(
              state,
              buffer,
              buffer.richText.withSyncedDocument(Some(updatedDocument), buffer.document.contentVersion)
            )
      case None =>
        state

  private def withEditedBuffer(state: AppState, buffer: Buffer, richText: RichTextState): AppState =
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updated(
          buffer.id,
          buffer.copy(document = buffer.document.copy(isDirty = true, isNewEmpty = false), richText = richText)
        )
      )
    )

  /** The buffer's rich-text document, or a fresh one from its plain text when there is none or it has gone stale.
    * `O(1)` in the common (in-sync) case (`#1663`): `buffer.document.content.collect()` -- itself `O(n)` -- is only
    * ever forced inside `getOrElse`, so it isn't paid unless the document actually needs rebuilding.
    */
  private def currentDocument(buffer: Buffer): RichTextDocument =
    buffer.richText.richTextDocument
      .filter(_ => buffer.richTextInSync)
      .getOrElse(RichTextDocument.fromPlainText(buffer.document.content.collect()))

  private def selectionRanges(buffer: Buffer): List[RichTextRange] =
    buffer.allSelections.filter(selection => selection.start != selection.end).map(richTextRange)

  private def paragraphRanges(buffer: Buffer): List[RichTextRange] =
    val selections = selectionRanges(buffer)
    if selections.nonEmpty then selections
    else
      buffer.editing.cursorPositions.distinct.map { cursor =>
        val position = RichTextPosition(cursor.line, cursor.column)
        RichTextRange(start = position, end = position)
      }

  private def activeEditorBuffer(state: AppState): Option[Buffer] =
    state.persisted.layout.activeEditorPaneId
      .flatMap(state.persisted.layout.editorPanes.get)
      .flatMap(_.bufferId)
      .flatMap(state.persisted.buffers.get)

  private def richTextRange(selection: Selection): RichTextRange =
    RichTextRange(
      start = RichTextPosition(selection.start.line, selection.start.column),
      end = RichTextPosition(selection.end.line, selection.end.column)
    )
