package com.serenity.state.models

/** The notice strip (#2570 item 9) is one band, so of the notices on screen exactly one is shown and the rest queue
  * behind it. A question that has focus is shown while it has it; otherwise the newest question is, since its asker is
  * waiting; otherwise the newest notice.
  */
object NoticeStrip:

  /** The notice on the strip, and how many are queued behind it. */
  final case class Shown(surface: UiSurface, notice: Notice, queued: Int)

  def shown(surfaces: List[UiSurface], focus: Focus): Option[Shown] =
    val notices = surfaces.collect {
      case surface @ UiSurface(_, SurfaceContent.Notice(notice, _), _, _) =>
        surface -> notice
    }
    val questions = notices.filter(_._2.prompt.isDefined)
    val focused   = questions.find((surface, _) => focus == Focus.Surface(surface.id))
    focused.orElse(questions.lastOption).orElse(notices.lastOption).map { (surface, notice) =>
      Shown(surface, notice, notices.size - 1)
    }
