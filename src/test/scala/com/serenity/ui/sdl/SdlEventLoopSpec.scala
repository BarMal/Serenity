package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{
  ConcurrentLinkedQueue,
  CountDownLatch,
  LinkedBlockingQueue,
  RejectedExecutionException,
  Semaphore,
  TimeUnit
}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The thread SDL lives on, with a source of events the spec controls in SDL's place: it waits until something arrives,
  * as SDL does, and says how often it was asked.
  */
class SdlEventLoopSpec extends AnyFlatSpec with Matchers:

  final private class Scripted extends SdlEventLoop.Source:
    private val arriving = new LinkedBlockingQueue[Option[SdlEvent.Stamped]]()
    val waiting          = new Semaphore(0)
    val wakes            = new AtomicInteger(0)

    def arrive(event: SdlEvent.Stamped): Unit = arriving.put(Some(event))

    def next(mayWait: Boolean): SdlEventLoop.Batch =
      if mayWait then
        waiting.release()
        SdlEventLoop.Batch(arriving.take().toList, scale = 2.0)
      else SdlEventLoop.Batch(Option(arriving.poll()).flatten.toList, scale = 2.0)

    def wake(): Unit =
      val _ = wakes.incrementAndGet()
      arriving.put(None)

  private def key(at: Long): SdlEvent.Stamped =
    SdlEvent.Stamped(SdlEvent.Key(down = true, repeat = false, scancode = 0, key = 0x61, modifiers = 0), at)

  private def withLoop[A](use: (SdlEventLoop, Scripted) => A): A =
    SdlEventLoop
      .resource("event loop spec")
      .use(loop =>
        val source = new Scripted
        IO(source)
          .flatTap(attached => IO(loop.attach(attached)).evalOn(loop))
          .flatMap(_ => IO.blocking(use(loop, source)))
      )
      .timeout(20.seconds)
      .unsafeRunSync()

  private def ran(loop: SdlEventLoop): Boolean =
    val done = new CountDownLatch(1)
    loop.execute(() => done.countDown())
    done.await(5, TimeUnit.SECONDS)

  "SDL's event loop" should "hand over an event that arrives while it waits" in
    withLoop { (loop, source) =>
      val asked = loop.nextBatch.unsafeToFuture()
      source.arrive(key(1L))
      scala.concurrent.Await.result(asked, 5.seconds) shouldBe SdlEventLoop.Batch(List(key(1L)), 2.0)
    }

  it should "keep the events that arrive before anyone asks, in order" in
    withLoop { (loop, source) =>
      (1L to 3L).foreach(at => source.arrive(key(at)))
      val seen =
        Iterator.continually(loop.nextBatch.unsafeRunSync().events).scanLeft(List.empty[SdlEvent.Stamped])(_ ++ _)
      seen.find(_.size == 3).map(_.map(_.timestampNanos)) shouldBe Some(List(1L, 2L, 3L))
    }

  it should "run a task that is posted while it waits for events" in
    withLoop((loop, _) => (1 to 200).forall(_ => ran(loop)) shouldBe true)

  it should "run tasks on its own thread, in the order they were posted" in
    withLoop { (loop, _) =>
      val order   = new ConcurrentLinkedQueue[(Int, String)]()
      val allDone = new CountDownLatch(100)
      (1 to 100).foreach(index =>
        loop.execute { () =>
          val _ = order.add((index, Thread.currentThread.getName))
          allDone.countDown()
        }
      )
      allDone.await(5, TimeUnit.SECONDS) shouldBe true
      order.asScala.toList.map(_._1) shouldBe (1 to 100).toList
      order.asScala.map(_._2).toSet shouldBe Set("event loop spec")
    }

  it should "stay in its wait while nothing happens, instead of looking again and again" in
    withLoop { (loop, source) =>
      source.waiting.tryAcquire(5, TimeUnit.SECONDS) shouldBe true
      // The wake for the task that attached the source can land after that task has run, and ends one wait more.
      source.waiting.tryAcquire(2, 300, TimeUnit.MILLISECONDS) shouldBe false
    }

  it should "wake the wait once for a run of tasks that find it waiting" in
    withLoop { (loop, source) =>
      val gate    = new CountDownLatch(1)
      val started = new CountDownLatch(1)
      loop.execute(() =>
        started.countDown()
        val _ = gate.await(5, TimeUnit.SECONDS)
      )
      started.await(5, TimeUnit.SECONDS) shouldBe true
      val before = source.wakes.get
      (1 to 50).foreach(_ => loop.execute(() => ()))
      source.wakes.get - before should be <= 1
      gate.countDown()
      ran(loop) shouldBe true
    }

  it should "look for events between tasks, so a busy window still takes its keys" in
    withLoop { (loop, source) =>
      def again: Runnable = () => loop.execute(again)
      loop.execute(again)
      source.arrive(key(7L))
      loop.nextBatch.timeout(5.seconds).unsafeRunSync().events shouldBe List(key(7L))
    }

  it should "carry on after a task fails" in
    withLoop { (loop, _) =>
      loop.execute(() => throw new IllegalStateException("boom"))
      ran(loop) shouldBe true
    }

  it should "run tasks before it is given a source, and after it is taken away" in
    SdlEventLoop
      .resource("event loop spec")
      .use(loop =>
        IO.blocking {
          ran(loop) shouldBe true
          loop.execute(() => loop.attach(new Scripted))
          ran(loop) shouldBe true
          loop.execute(() => loop.detach())
          ran(loop) shouldBe true
        }
      )
      .unsafeRunSync()

  it should "refuse a task once it has ended, rather than leave its caller waiting" in {
    val ended = SdlEventLoop.resource("event loop spec").use(IO.pure).unsafeRunSync()
    a[RejectedExecutionException] should be thrownBy ended.execute(() => ())
  }
