package com.serenity.state.manager

import cats.effect.IO
import com.serenity.TestTemp
import com.serenity.session.DiscardedCopies
import org.typelevel.log4cats.noop.NoOpLogger

/** A discarded-copies store of its own in a fresh temporary folder, for fixtures that build file persistence by hand.
  */
object TestDiscardedCopies:

  def fresh(): DiscardedCopies =
    DiscardedCopies.create(TestTemp.directory("test-discarded-copies").resolve("discarded"), NoOpLogger.impl[IO])
