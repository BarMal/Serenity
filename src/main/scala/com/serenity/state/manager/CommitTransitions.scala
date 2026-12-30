package com.serenity.state.manager

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.keystroke.events.{Event, SettingsPreviewAbandoned}
import com.serenity.state.models.{AppState, SurfaceId}
import org.typelevel.log4cats.Logger

/** Follow-ups of a commit that only compare its two states: the modal that opened or closed, and a settings preview the
  * commit abandoned.
  */
private[manager] object CommitTransitions:

  def logModalTransition(logger: Logger[IO], before: AppState, after: AppState): IO[Unit] =
    (modalId(before), modalId(after)) match
      case (beforeId, afterId) if beforeId != afterId =>
        logger.debug(
          s"[STATE MODAL] before=${beforeId.getOrElse("none")} " +
            s"after=${afterId.getOrElse("none")} focus=${after.persisted.focus}"
        )
      case _ => IO.unit

  /** A preview that `prepareCommit` put back because the runner went away leaves the font loader on the previewed
    * fonts; the event makes the reducers ask for them to be reloaded.
    */
  def reapplyAbandonedPreview(enqueue: Event => IO[Unit], before: AppState, after: AppState): IO[Unit] =
    enqueue(SettingsPreviewAbandoned).whenA(
      before.runtime.pendingSetting.isDefined && after.runtime.pendingSetting.isEmpty &&
        before.persisted.config != after.persisted.config
    )

  private def modalId(state: AppState): Option[SurfaceId] =
    state.topModal.map(_.id).orElse(state.modalSurface.map(_.id))
