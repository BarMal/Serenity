package com.serenity.state.manager

import com.serenity.lsp.config.LanguageId
import com.serenity.state.models.Buffer
import com.serenity.ui.theme.MarkdownSourceStyling

/** Whether an edit within one line of Markdown changed the look of text it did not touch. Rows the line wraps onto then
  * draw differently with the same text at the same carets, which a comparison of their layouts cannot see.
  */
private[manager] object MarkdownLineRestyle:

  /** `[start, end)` is the range of `after`'s text the edit replaced. */
  def beyondEdit(before: Buffer, after: Buffer, start: Int, end: Int): Boolean =
    after.document.language.contains(LanguageId.Markdown) && {
      val (line, column) = after.document.content.offsetToLineColumn(start)
      val was            = before.document.content.getLine(line).getOrElse("")
      val now            = after.document.content.getLine(line).getOrElse("")
      val kept           = math.min(column, math.min(was.length, now.length))
      val keptAfter      = math.max(0, math.min(now.length - column - (end - start), was.length - kept))
      MarkdownSourceStyling.restylesAround(was, now, kept, keptAfter)
    }
