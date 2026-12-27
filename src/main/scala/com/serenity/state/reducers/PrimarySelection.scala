package com.serenity.state.reducers

import com.serenity.state.models.AppState

/** What the Linux primary selection holds (#3143): the active buffer's selected text, joined as a copy of it is. */
object PrimarySelection:

  /** Whether `after` can select other text than `before`, checked without slicing either: a batch that moved no
    * selection and edited nothing is the common case, and the text of a large selection is not cheap to build.
    */
  def mayDiffer(before: AppState, after: AppState): Boolean =
    (before.activeBuffer, after.activeBuffer) match
      case (Some(was), Some(now)) =>
        was.id != now.id || was.editing.cursors != now.editing.cursors || (was.document.content ne now.document.content)
      case (was, now) => was.isDefined != now.isDefined

  /** `None` with nothing selected, which leaves the primary selection as it was: deselecting never clears it. */
  def textOf(state: AppState): Option[String] =
    state.activeBuffer
      .map(EditorCursorMovement.selectedTexts)
      .filter(_.nonEmpty)
      .map(_.mkString("\n"))
