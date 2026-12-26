package com.serenity.state.models

import com.serenity.rope.{Balance, ChangeSet, MapMode, Rope}

/** Carries a buffer's find results across an edit, as [[DiagnosticsEditRemap]] carries its diagnostics: a highlight
  * stays on its word until the search runs again, which re-matches every result anyway, so one the edit broke is never
  * painted. Results on lines below the edited ones move by the lines it added or removed, without touching the text.
  */
object FindResultsEditRemap:

  /** `next` with the find results of every buffer whose text differs from its text in `previous` moved with the edit,
    * where the edit left the results as they were: a buffer whose results the commit itself set is left alone.
    */
  def carried(previous: AppState, next: AppState): AppState =
    if previous.persisted.buffers eq next.persisted.buffers then next
    else
      val moved = next.persisted.buffers.foldLeft(next.persisted.buffers) {
        case (buffers, (id, buffer)) =>
          val carried = for
            before <- previous.persisted.buffers.get(id)
            if before.document.content ne buffer.document.content
            found <- buffer.findState
            if before.findState.exists(_ eq found)
          yield buffer.copy(findState = Some(through(found, before, buffer)))
          carried.fold(buffers)(buffers.updated(id, _))
      }
      if moved eq next.persisted.buffers then next
      else next.copy(persisted = next.persisted.copy(buffers = moved))

  private def through(found: FindState, before: Buffer, after: Buffer): FindState =
    val (was, now) = (before.document.content, after.document.content)
    val change = after.document
      .changeFrom(before.document)
      .getOrElse(ChangeSet.fromDiff(was, now)(using Balance.default))
    change.oldEnvelope.fold(found) { (from, to) =>
      val (startLine, startColumn) = was.offsetToLineColumn(from)
      val endLine                  = was.offsetToLineColumn(to)._1
      val lineShift                = now.newlineCount - was.newlineCount
      found.copy(results = found.results.map { result =>
        if result.line < startLine || (result.line == startLine && result.column < startColumn) then result
        else if result.line > endLine then result.copy(line = result.line + lineShift)
        else mapped(result, change, was, now)
      })
    }

  private def mapped(result: FindResult, change: ChangeSet, was: Rope, now: Rope): FindResult =
    val (line, column) =
      now.offsetToLineColumn(change.mapPos(was.lineColumnToOffset(result.line, result.column), MapMode.AnchorStart))
    FindResult(line, column)
