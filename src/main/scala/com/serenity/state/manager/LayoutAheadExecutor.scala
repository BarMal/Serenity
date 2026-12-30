package com.serenity.state.manager

import java.util.concurrent.Executor

/** The threads that lay out what the next page move will show. Apart from [[ScrollCountExecutor]]'s, where a
  * certificate for each font size zoomed through, or a long document's count, kept a page waiting its turn (#2618).
  */
object LayoutAheadExecutor:

  /** A page's rows and its scene are laid out side by side. */
  private val Threads = 2

  lazy val shared: Executor = ScrollCountExecutor.pool(Threads, "serenity-layout-ahead")
