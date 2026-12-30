package com.serenity.state.models

import com.serenity.lsp.model.{Diagnostic, LspPosition, LspRange}
import com.serenity.rope.{Balance, ChangeSet, MapMode, Rope}

/** Carries published diagnostics across edits, so a squiggle or gutter mark stays on its text until the server or the
  * next spell check says something new, as a decoration in VS Code or an extmark in Neovim does (#1924, #1929).
  */
object DiagnosticsEditRemap:

  /** The code of a diagnostic that judges the one word it covers, as spell check's unknown-word marks do. */
  val WordJudgementCode: String = "unknown-word"

  /** Whether `diagnostic` is a verdict on the exact word under it, which an edit that changes that word ends (#3312).
    */
  def judgesWord(diagnostic: Diagnostic): Boolean = diagnostic.code.contains(WordJudgementCode)

  /** Whether `diagnostic` ends before an edit that starts at `startLine`, `startColumn` can reach it. A verdict on a
    * word is reached by text typed against its end, which may join the word; any other range keeps its text then.
    */
  private[models] def endsBeforeEdit(diagnostic: Diagnostic, startLine: Int, startColumn: Int): Boolean =
    val end = diagnostic.range.end
    end.line < startLine ||
    (end.line == startLine && (end.character < startColumn || (end.character == startColumn && !judgesWord(
      diagnostic
    ))))

  /** `next` with the diagnostics of every buffer whose text differs from its text in `previous` moved with the edit. A
    * commit that leaves the buffers map alone costs nothing, and an edit pays only for the buffer it touched.
    */
  def carried(previous: AppState, next: AppState): AppState =
    val held = next.runtime.languageService.diagnosticsState
    if held.diagnostics.isEmpty || (previous.persisted.buffers eq next.persisted.buffers) then next
    else
      val remapped = next.persisted.buffers.valuesIterator.foldLeft(held) { (state, buffer) =>
        previous.persisted.buffers
          .get(buffer.id)
          .filter(before => before.document.content ne buffer.document.content)
          .fold(state)(before => remappedFor(next, state, before, buffer))
      }
      if remapped eq held then next
      else
        next.copy(runtime =
          next.runtime.copy(languageService = next.runtime.languageService.copy(diagnosticsState = remapped))
        )

  private def remappedFor(next: AppState, state: DiagnosticsState, before: Buffer, after: Buffer): DiagnosticsState =
    val uri = next.runtime.bufferIndexMemos.uriFor(after)
    state.diagnostics.get(uri).fold(state) { found =>
      val change = after.document
        .changeFrom(before.document)
        .getOrElse(ChangeSet.fromDiff(before.document.content, after.document.content)(using Balance.default))
      val carry = found.carried(change, before.document.content, after.document.content)
      val moved = carry.diagnostics
      if moved eq found then state
      else
        state
          .recordingMove(
            uri,
            DiagnosticsMove(found, moved, carry.lines, Some(carry.retouched), carry.shiftedFrom)
          )
          .copy(
            diagnostics = if moved.isEmpty then state.diagnostics - uri else state.diagnostics.updated(uri, moved),
            // A verdict dropped because its word changed leaves marks that are no longer the last check's carried
            // through the edits, which a windowed publish relies on, so the next publish rebuilds the document.
            spellBases = state.spellBases
              .get(uri)
              .filter(base => (base.shown eq found) && !carry.judgementsDropped)
              .fold(state.spellBases - uri)(base => state.spellBases.updated(uri, base.copy(shown = moved)))
          )
    }

  def through(diagnostics: List[Diagnostic], change: ChangeSet, before: Rope, after: Rope): List[Diagnostic] =
    throughWithLines(diagnostics, change, before, after)._1

  /** `diagnostics` of `before` as they stand in `after`, the text `change` made of it, with the rows of those that
    * moved or went. A range keeps its text when text is typed against either end; one whose text the edit removed is
    * dropped, so deleting a flagged word clears its squiggle at once. A diagnostic without a range of text (a
    * dictionary that failed to load) stays where it was. What the edit cannot have moved -- everything ending before
    * it, and everything below it when it adds no line -- is neither converted nor copied past the last diagnostic that
    * did move, and the very list comes back when that is everything.
    */
  private def throughWithLines(
    diagnostics: List[Diagnostic],
    change: ChangeSet,
    before: Rope,
    after: Rope
  ): (List[Diagnostic], Set[Int]) =
    change.oldEnvelope match
      case Some((from, to)) if diagnostics.nonEmpty =>
        val (startLine, startColumn) = before.offsetToLineColumn(from)
        val endLine                  = before.offsetToLineColumn(to)._1
        val addsLines                = after.newlineCount != before.newlineCount
        def untouched(diagnostic: Diagnostic): Boolean =
          val range = diagnostic.range
          range.start == range.end || endsBeforeEdit(diagnostic, startLine, startColumn) ||
          (!addsLines && range.start.line > endLine)
        val lastTouched = diagnostics.lastIndexWhere(!untouched(_))
        if lastTouched < 0 then (diagnostics, Set.empty)
        else
          val (head, unmoved) = diagnostics.splitAt(lastTouched + 1)
          val carried = head.foldRight(unmoved) { (diagnostic, rest) =>
            if untouched(diagnostic) then diagnostic :: rest
            else moved(diagnostic, change, before, after).fold(rest)(_ :: rest)
          }
          val lines = head.iterator
            .filterNot(untouched)
            .flatMap { diagnostic =>
              AnnotationLineIndex.spannedLines(diagnostic) ++
                moved(diagnostic, change, before, after).toList.flatMap(AnnotationLineIndex.spannedLines)
            }
            .toSet
          (carried, lines)
      case _ => (diagnostics, Set.empty)

  /** `diagnostic` as it stands after `change`, or `None` once the edit removed its text. A verdict on a word goes too
    * when the word it judged is no longer there as it was -- its text changed, or text joined either end -- since the
    * verdict says nothing of the new word, which the next check will judge (#3312).
    */
  private[models] def moved(diagnostic: Diagnostic, change: ChangeSet, before: Rope, after: Rope): Option[Diagnostic] =
    val range = diagnostic.range
    if range.start == range.end then Some(diagnostic)
    else
      val (from, until) = (offsetOf(before, range.start), offsetOf(before, range.end))
      val start         = change.mapPos(from, MapMode.AnchorStart)
      val end           = change.mapPos(until, MapMode.AnchorEnd)
      Option.when(end > start && (!judgesWord(diagnostic) || sameWord(before, from, until, after, start, end)))(
        diagnostic.copy(range = LspRange(positionOf(after, start), positionOf(after, end)))
      )

  /** Where `diagnostic`'s text stands after `change`, whether or not the diagnostic itself survives it: the cells a
    * dropped verdict's underline was carried to, which a frame must redraw as well as the ones it was on.
    */
  private[models] def positionalRange(
    diagnostic: Diagnostic,
    change: ChangeSet,
    before: Rope,
    after: Rope
  ): Option[LspRange] =
    val range = diagnostic.range
    val start = change.mapPos(offsetOf(before, range.start), MapMode.AnchorStart)
    val end   = change.mapPos(offsetOf(before, range.end), MapMode.AnchorEnd)
    Option.when(end > start)(LspRange(positionOf(after, start), positionOf(after, end)))

  /** Whether `diagnostic`, a verdict on a word, goes through `change` only because its word changed: its text survives
    * the edit, but not as the word it judged.
    */
  private[models] def judgementDropped(diagnostic: Diagnostic, change: ChangeSet, before: Rope, after: Rope): Boolean =
    judgesWord(diagnostic) && diagnostic.range.start != diagnostic.range.end && {
      val (from, until) = (offsetOf(before, diagnostic.range.start), offsetOf(before, diagnostic.range.end))
      val start         = change.mapPos(from, MapMode.AnchorStart)
      val end           = change.mapPos(until, MapMode.AnchorEnd)
      end > start && !sameWord(before, from, until, after, start, end)
    }

  /** Whether `after` from `start` to `end` is the word `before` held from `from` to `until`: the same text, with no
    * word character joined to either end.
    */
  private def sameWord(before: Rope, from: Int, until: Int, after: Rope, start: Int, end: Int): Boolean =
    def wordCharAt(offset: Int): Boolean =
      offset >= 0 && offset < after.weight && isWordChar(after.sliceString(offset, offset + 1).charAt(0))
    end - start == until - from && after.sliceString(start, end) == before.sliceString(from, until) &&
    !wordCharAt(start - 1) && !wordCharAt(end)

  /** A character a word continues with: a letter, mark or digit, or an apostrophe joining two parts. */
  private def isWordChar(char: Char): Boolean =
    Character.isLetterOrDigit(char) || Character.getType(char) == Character.NON_SPACING_MARK ||
      Character.getType(char) == Character.COMBINING_SPACING_MARK || char == '\'' || char == '’' || char == 'ʼ'

  private def offsetOf(text: Rope, position: LspPosition): Int =
    text.lineColumnToOffset(position.line, position.character)

  private def positionOf(text: Rope, offset: Int): LspPosition =
    val (line, column) = text.offsetToLineColumn(offset)
    LspPosition(line, column)
