package com.serenity.app

import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import com.serenity.state.manager.ScrollCountNotice
import com.serenity.state.models.Damage

/** How a background scroll count's finished panes reach the render loop. */
private[serenity] object ScrollCountWiring:

  /** Owned by the run that listens, and acquired after what the listener uses, so it is closed before that is released.
    */
  def noticeResource: Resource[IO, ScrollCountNotice] =
    Resource.make(IO(new ScrollCountNotice))(notice => IO(notice.close()))

  /** A pane whose rows a background count has finished measuring has a bar to draw: tell the render loop. */
  def damageOnScrollCounted(
    notice: ScrollCountNotice,
    emitDamage: Damage => IO[Unit],
    dispatcher: Dispatcher[IO]
  ): IO[Unit] =
    IO(notice.listen(paneId => dispatcher.unsafeRunAndForget(emitDamage(Damage.Scrollbar(paneId)))))
