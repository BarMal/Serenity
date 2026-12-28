package com.serenity.ui.renderer

import com.serenity.lsp.model.Diagnostic
import com.serenity.state.models.{AnnotationLineIndex, DiagnosticsMove, LineDiagnostics}

/** A frame's visible-line annotations carried from the last frame's through an edit, instead of looked up again on
  * every visible line (#2445). Typing replaces a buffer's annotation index on every key, though it moves the
  * diagnostics of a line or two.
  */
object LineAnnotationsCarry:

  /** `held` -- `before`'s diagnostics on the visible lines -- updated to `now`'s: the lines whose diagnostics changed
    * are looked up again (`onLine`), and every other line keeps what it had. `None` when that would be wrong: an edit
    * that shifted the lines below it moves their marks without naming those lines, so every line keyed below the shift
    * would keep marks that are no longer there. Also `None` without a move of the edit's own: finding the changed lines
    * would mean diffing every mark in the document, which costs more than looking up the visible lines again.
    */
  def diagnosticsCarried(
    held: Map[Int, List[Diagnostic]],
    before: LineDiagnostics,
    now: LineDiagnostics,
    move: Option[DiagnosticsMove],
    visible: Int => Boolean
  ): Option[Map[Int, List[Diagnostic]]] =
    diagnosticsCarried(held, before, now, move, visible, now.onLine)

  /** As above, with each changed line's diagnostics found by `onLine`. */
  def diagnosticsCarried(
    held: Map[Int, List[Diagnostic]],
    before: LineDiagnostics,
    now: LineDiagnostics,
    move: Option[DiagnosticsMove],
    visible: Int => Boolean,
    onLine: Int => List[Diagnostic]
  ): Option[Map[Int, List[Diagnostic]]] =
    val ownMove = move.filter(known => (known.before eq before) && (known.after eq now))
    Option.when((before eq now) || ownMove.exists(_.shiftedFrom.isEmpty)) {
      AnnotationLineIndex.changedLines(before, now, ownMove).filter(visible).foldLeft(held) { (carried, line) =>
        val found = onLine(line)
        if found.isEmpty then carried - line else carried.updated(line, found)
      }
    }

  /** `held`, worked out for `previous`, made `key`'s: kept whole but for the diagnostics, which are carried. `None`
    * when the two keys show other lines, comments or keywords, or the diagnostics cannot be carried.
    */
  def annotationsCarried(
    previous: LineAnnotationsKey,
    held: LineAnnotations,
    key: LineAnnotationsKey,
    move: Option[DiagnosticsMove]
  ): Option[LineAnnotations] =
    val alikeButForDiagnostics =
      (previous.index.comments eq key.index.comments) && previous.showResolved == key.showResolved &&
        previous.terms == key.terms && (key.terms.isEmpty || (previous.content eq key.content)) &&
        previous.lines == key.lines
    Option
      .when(alikeButForDiagnostics)(key.lines)
      .flatMap { lines =>
        diagnosticsCarried(
          held.diagnosticsByLine,
          previous.index.lineDiagnostics,
          key.index.lineDiagnostics,
          move,
          lines.contains
        )
      }
      .map(diagnostics => held.copy(diagnosticsByLine = diagnostics))
