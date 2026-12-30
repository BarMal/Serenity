package com.serenity.ui.layout

import com.serenity.config.NoticePlacement
import com.serenity.state.models.{AppState, NoticeStrip, SurfaceId}

/** Where the notice strip (#2570 item 9) goes: one band across the top or the bottom edge, as wide as the window up to
  * [[NoticeContent.MaxFrameWidth]] and centred beyond that.
  *
  * A question pushes the window's chrome and text inward, so the strip takes rows that were not the text's and nothing
  * the question is about is hidden while it waits. An info or a warning overlays the text just inside the chrome, so
  * the page does not jump and the tab bar or the status line stays uncovered. Either way the strip is never more than
  * half the window.
  */
object NoticeStripLayout:

  /** The rows the strip takes from the top and from the bottom of the window by pushing the chrome inward. */
  final case class PushedRows(top: Int, bottom: Int)

  object PushedRows:
    val NoRows: PushedRows = PushedRows(0, 0)

  def pushedRows(state: AppState, viewport: ViewportSize, inset: Int): PushedRows =
    state.noticeStrip.filter(_.notice.prompt.isDefined).fold(PushedRows.NoRows) { shown =>
      val height = heightOf(shown, viewport, inset)
      state.persisted.config.surfaceConfig.noticePlacement match
        case NoticePlacement.Top    => PushedRows(height, 0)
        case NoticePlacement.Bottom => PushedRows(0, height)
    }

  /** The strip's frame, if a notice is on screen; `frame` is the window's chrome, already pushed in for a question. */
  def placed(state: AppState, viewport: ViewportSize, frame: ChromeFrame): Option[(SurfaceId, LayoutRect)] =
    state.noticeStrip.map { shown =>
      val height = heightOf(shown, viewport, frame.inset)
      val width  = NoticeContent.frameWidth(frame.panelBounds.width)
      val x      = frame.panelBounds.x + (frame.panelBounds.width - width) / 2
      val pushed = shown.notice.prompt.isDefined
      val y = state.persisted.config.surfaceConfig.noticePlacement match
        case NoticePlacement.Top =>
          if pushed then frame.noticeTop else frame.tabBarRect.fold(frame.panelBounds.y)(_.bottom)
        case NoticePlacement.Bottom =>
          if pushed then viewport.height - height
          else frame.gutterRect.fold(frame.panelBounds.bottom)(_.y) - height
      shown.surface.id -> LayoutRect(x, y, width, height)
    }

  private def heightOf(shown: NoticeStrip.Shown, viewport: ViewportSize, inset: Int): Int =
    val width = NoticeContent.frameWidth(viewport.width - 2 * inset)
    math.max(1, math.min(NoticeContent.frameHeight(shown.notice, shown.queued, width), viewport.height / 2))
