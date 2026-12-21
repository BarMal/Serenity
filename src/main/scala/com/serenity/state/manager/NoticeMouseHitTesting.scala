package com.serenity.state.manager

import cats.syntax.all.*
import com.serenity.keystroke.events.MouseClick
import com.serenity.state.models.*
import com.serenity.state.reducers.{NoticeReducer, Transition}
import com.serenity.ui.layout.{EditorLayoutContract, NoticeContent, SurfaceFrameLayout}

/** Clicks on a question notice: a choice answers it at once, any other part of the strip focuses it, and a click
  * outside a focused question leaves focus, then carries on to whatever is under the pointer. It reads the cell the
  * pointer is over, which the window and the terminal both report, against the same frame and rows the notice is
  * painted from.
  */
private[manager] object NoticeMouseHitTesting:

  /** `true` when the click was for a question notice and goes no further. */
  def click(click: MouseClick, state: AppState, authoritativeScene: AuthoritativeUiScene): Transition[Boolean] =
    hit(click, state, authoritativeScene) match
      case Some((surface, notice, rowInContent, cellInContent, frameWidth)) =>
        NoticeContent
          .choiceAt(notice, state.noticeStrip.fold(0)(_.queued), frameWidth, rowInContent, cellInContent)
          .flatMap(index => notice.prompt.map(_.id -> index)) match
          case Some((promptId, index)) =>
            Transition.get
              .flatMap { current =>
                val answered = NoticeReducer.answered(current, promptId, Some(index))
                Transition.set(answered.state) >> Transition.emitAll(answered.effects)
              }
              .as(true)
          case None =>
            Transition.modify(NoticeReducer.focusedOnSurface(_, surface.id)).as(true)
      case None =>
        Transition.modify(NoticeReducer.unfocused).as(false)

  private def hit(
    click: MouseClick,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[(UiSurface, Notice, Int, Int, Int)] =
    for
      viewportSize <- state.runtime.viewportSize
      scene = authoritativeScene.forState(state, viewportSize)
      found <- state.runtime.uiSurfaces.flatMap { surface =>
        surface.content match
          case SurfaceContent.Notice(notice, _) if notice.prompt.isDefined =>
            for
              frame <- scene
                .floatingRect(surface.id)
                .orElse(EditorLayoutContract.overlayRectFor(surface.id, scene.calculatedLayout))
              if frame.contains(click.col, click.row)
            yield
              val content = SurfaceFrameLayout.forContent(frame, surface.content).contentRect
              (surface, notice, click.row - content.y, click.col - content.x, frame.width)
          case _ => None
      }.lastOption
    yield found
