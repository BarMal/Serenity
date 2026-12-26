package com.serenity

import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicInteger
import javax.swing.JPanel

import scala.concurrent.ExecutionContext
import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.effect.unsafe.{IORuntime, IORuntimeConfig}
import com.serenity.input.InputRouter
import com.serenity.keystroke.events.{Event, InsertChar}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.terminal.SwingInputHandler
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How the input loop waits for the event thread's next key. */
class SwingInputHandlerWaitSpec extends AnyFlatSpec with Matchers:

  private val StreamObservationTimeout = 10.seconds
  private val IdleBeforeInput          = 100.millis
  private val KeysTyped                = 5000
  private val TypingTime               = 3.seconds
  private val DelaySteps               = 250
  private val DelayStepNanos           = 200L

  "SwingInputHandler" should "hold no thread while it waits for input, and still see the input as it comes" in {
    val handler         = typingHandler()
    val blockingTasks   = new AtomicInteger(0)
    val (runtime, stop) = runtimeCounting(blockingTasks)

    val program = for
      stream <- handler.inputBatches.take(1).compile.toList.start
      _      <- IO.sleep(IdleBeforeInput) >> IO(handler.submitTypedChar('a'))
      taken  <- stream.joinWithNever
    yield taken.map(_.size)

    val taken =
      try program.unsafeRunTimed(StreamObservationTimeout)(using runtime)
      finally stop()

    taken shouldBe Some(List(1))
    blockingTasks.get shouldBe 0
  }

  it should "stop at once when its stream is cancelled while idle, and give a later stream the input after it" in {
    val handler = typingHandler()

    val program = for
      stream    <- handler.eventStream.compile.drain.start
      _         <- IO.sleep(IdleBeforeInput)
      cancelled <- stream.cancel.as(true).timeoutTo(StreamObservationTimeout, IO.pure(false))
      _         <- IO(handler.submitTypedChar('a'))
      later     <- handler.eventStream.take(1).compile.toList
    yield (cancelled, later)

    program.unsafeRunTimed(StreamObservationTimeout * 3) shouldBe Some((true, List(InsertChar('a'))))
  }

  it should "miss no key typed at the moment it starts waiting" in {
    val handler = typingHandler()
    val taken   = new AtomicInteger(0)

    // The typist waits for each key to be taken, then a little longer every time, so keys land all through the reader's
    // next look at the queue and its wait. No later key wakes the reader for a missed one, so a miss is a key that is
    // never taken; a busy machine only makes the typist stop sooner.
    val typist = IO.interruptible {
      val stopAt = System.nanoTime() + TypingTime.toNanos
      @annotation.tailrec
      def typeFrom(key: Int): Int =
        if key == KeysTyped || System.nanoTime() > stopAt then key
        else
          val due = System.nanoTime() + key % DelaySteps * DelayStepNanos
          spinWhile(System.nanoTime() < due)
          handler.submitTypedChar('a')
          val givenUpAt = System.nanoTime() + StreamObservationTimeout.toNanos
          spinWhile(taken.get <= key && System.nanoTime() < givenUpAt)
          if taken.get <= key then key + 1 else typeFrom(key + 1)
      typeFrom(0)
    }
    val reader = handler.inputBatches.evalMap(batch => IO(taken.addAndGet(batch.size))).compile.drain

    val typed = reader.background.surround(typist).unsafeRunSync()
    taken.get shouldBe typed
  }

  @annotation.tailrec
  private def spinWhile(waiting: => Boolean): Unit =
    if waiting then
      Thread.onSpinWait()
      spinWhile(waiting)

  private def typingHandler(): SwingInputHandler[IO, Event] =
    val router = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    new SwingInputHandler[IO, Event](new JPanel(), router, () => CellMetrics(8, 16, 13))

  /** A runtime of plain executors: the default one runs blocking work on its own compute threads, where it cannot be
    * counted.
    */
  private def runtimeCounting(blockingTasks: AtomicInteger): (IORuntime, () => Unit) =
    val compute                    = Executors.newFixedThreadPool(2)
    val blocking                   = Executors.newCachedThreadPool()
    val (scheduler, stopScheduler) = IORuntime.createDefaultScheduler("swing-input-scheduler")
    val counted = ExecutionContext.fromExecutor { task =>
      val _ = blockingTasks.incrementAndGet()
      blocking.execute(task)
    }
    val stop = () =>
      val _ = compute.shutdownNow()
      val _ = blocking.shutdownNow()
      stopScheduler()
    (IORuntime(ExecutionContext.fromExecutor(compute), counted, scheduler, () => (), IORuntimeConfig()), stop)
