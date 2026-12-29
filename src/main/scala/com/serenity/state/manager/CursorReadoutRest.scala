package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.state.models.*

/** When the cursor readout (#3225) is read, and when it shows. Nothing is computed on the typing path: a caret move or
  * an edit only restarts the rest lane, and the readout read for the old place stops showing at once because its anchor
  * no longer matches -- typing always wins. While anything else is open at the cursor the readout steps aside.
  */
private[manager] object CursorReadoutRest:

  /** The readout to paint, if any. */
  def shown(state: AppState): Option[CursorReadout] =
    state.runtime.cursorReadout.filter(readout =>
      state.persisted.config.interfaceConfig.readout.enabled && anchorOf(state).contains(readout.anchor) &&
        !yielded(state)
    )

  /** Whether the commit from `previous` to `committed` put the caret somewhere it has not rested yet. */
  def restDue(committed: AppState, previous: AppState): Boolean =
    committed.persisted.config.interfaceConfig.readout.enabled && anchorOf(committed).isDefined &&
      (anchorOf(committed) != anchorOf(previous) || !previous.persisted.config.interfaceConfig.readout.enabled)

  /** What the readout says where the caret rests in `state`. */
  def readoutFor(state: AppState): Option[CursorReadout] =
    anchorOf(state).flatMap(CursorReadout.of(_, ReadoutItems.ranked(state)))

  /** `state` holding `readout`, unless the caret has moved on since it was read. */
  def withReadout(state: AppState, readout: CursorReadout): AppState =
    if anchorOf(state).contains(readout.anchor) then
      state.copy(runtime = state.runtime.copy(cursorReadout = Some(readout)))
    else state

  /** Restarts the rest after a commit that moved the caret. When it is over the place is posted back, and the readout
    * is read there -- once per rest, never on the typing path -- if the caret has not moved on.
    */
  def scheduleRest(
    committed: AppState,
    previous: AppState,
    submitAfter: (DebouncedEffect, IO[Unit]) => IO[Unit],
    post: EffectResult => IO[Unit]
  ): IO[Unit] =
    anchorOf(committed)
      .filter(_ => restDue(committed, previous))
      .traverse_(anchor =>
        submitAfter(
          DebouncedEffects.readout(committed.persisted.config.interfaceConfig.readout.restMillis.millis),
          post(EffectResult.ReadoutRested(anchor))
        )
      )

  /** The readout read where the caret rested, if it is still at `anchor`. */
  def rested(state: AppState, anchor: ReadoutAnchor): AppState =
    if !anchorOf(state).contains(anchor) then state
    else state.copy(runtime = state.runtime.copy(cursorReadout = readoutFor(state)))

  private def anchorOf(state: AppState): Option[ReadoutAnchor] =
    state.activeBuffer.map { buffer =>
      val cursor = buffer.editing.cursors.head
      ReadoutAnchor(buffer.id, buffer.document.contentVersion, cursor.position, cursor.selectionAnchor)
    }

  /** Anything open at the cursor: a peek, completion, the contextual toolbar or a context menu. */
  private def yielded(state: AppState): Boolean =
    state.runtime.uiSurfaces.exists(surface =>
      surface.presentation match
        case SurfacePresentation.Floating(_, SurfacePlacement.AboveCursor | SurfacePlacement.BelowCursor) => true
        case _ =>
          surface.content match
            case SurfaceContent.ContextMenu(_) | SurfaceContent.ContextualToolbar(_) => true
            case _                                                                   => false
    )
