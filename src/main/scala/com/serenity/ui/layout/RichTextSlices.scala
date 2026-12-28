package com.serenity.ui.layout

import com.serenity.richtext.{RichTextParagraph, RichTextRun}

/** The styled text a paragraph has over a span of its columns: its runs cut to the span, neighbours of one style
  * joined, so two spans compare alike wherever along the paragraph each sits.
  */
private[layout] object RichTextSlices:

  def of(paragraph: RichTextParagraph, from: Int, until: Int): List[RichTextRun] =
    paragraph.runs
      .foldLeft((List.empty[RichTextRun], 0)) {
        case ((taken, start), run) =>
          val end = start + run.text.length
          val cut =
            Option.when(end > from && start < until)(
              run.copy(text = run.text.substring(from.max(start) - start, until.min(end) - start))
            )
          (cut.fold(taken)(joined(taken, _)), end)
      }
      ._1
      .reverse

  private def joined(taken: List[RichTextRun], next: RichTextRun): List[RichTextRun] =
    taken match
      case last :: earlier if last.mergesWith(next) => last.copy(text = last.text + next.text) :: earlier
      case _                                        => next :: taken
