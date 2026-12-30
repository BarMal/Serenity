package com.serenity.frontend

/** How a window that presents frames on a thread of its own tells which of them are on screen (#3225). A frontend
  * without one, such as the terminal, has its frame on screen once its paint returns.
  */
trait FramePresenting:

  /** How many frames have been published to the window. */
  def published: Int

  /** Calls `shown` on the window's event thread each time it presents, with how many of the published frames that
    * presentation showed.
    */
  def onPresented(shown: Int => Unit): Unit
