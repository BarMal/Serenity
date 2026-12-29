package com.serenity.ui.terminal

import java.util.concurrent.atomic.AtomicReference

/** Who is told when the window presents a frame, on the event thread: the render benchmark's timer, and the runtime,
  * which learns from the number of published frames shown which model is on screen (#3225).
  */
final private[terminal] class FramePresentedListeners:

  private val benchmark = new AtomicReference[Option[() => Unit]](None)
  private val runtime   = new AtomicReference[Option[Int => Unit]](None)

  def setBenchmark(callback: () => Unit): Unit = benchmark.set(Some(callback))

  def setRuntime(shown: Int => Unit): Unit = runtime.set(Some(shown))

  def fire(shownFrames: Int): Unit =
    benchmark.get().foreach(_.apply())
    runtime.get().foreach(_(shownFrames))
