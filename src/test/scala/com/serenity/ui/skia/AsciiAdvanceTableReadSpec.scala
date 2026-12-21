package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Reading a font's ASCII table takes tens of milliseconds, so it is not paid inside the keystroke whose layout first
  * measures enough of the font: that measure, and every one until the table is read, shapes as it would below the
  * threshold, and the table is read once, on a thread of its own.
  */
class AsciiAdvanceTableReadSpec extends AnyFlatSpec with Matchers:

  private val Span = '~' - ' ' + 1

  private val font = ShapingMemos.FontKey(typeface = 1, size = 14f, skewX = 0f, scaleX = 1f, false, false)

  private def table: AsciiAdvanceTable =
    new AsciiAdvanceTable(
      Array.fill(Span)(7f),
      Array.fill(Span)(true),
      Array.fill(Span * Span)(true),
      Array.fill(Span * Span)(0f)
    )

  private def landed(memos: ShapingMemos): Option[AsciiAdvanceTable] =
    val deadline = System.nanoTime + TimeUnit.SECONDS.toNanos(5)
    Iterator
      .continually(Option(memos.asciiTables.get(font)))
      .takeWhile(found => found.isEmpty && System.nanoTime < deadline && { Thread.sleep(5); true })
      .foreach(_ => ())
    Option(memos.asciiTables.get(font))

  "Crossing a font's threshold" should "not wait for its table to be read" in {
    val memos   = new ShapingMemos()
    val release = new CountDownLatch(1)
    val readOn  = new AtomicReference[Thread]()
    val started = System.nanoTime
    val measured = AsciiAdvanceTable.measuredBy(memos, font, AsciiAdvanceTable.WorthReadingAfter.toInt) {
      readOn.set(Thread.currentThread)
      release.await(5, TimeUnit.SECONDS): Unit
      table
    }
    val waitedMs = (System.nanoTime - started) / 1_000_000L
    release.countDown()

    measured shouldBe None
    waitedMs should be < 1000L
    landed(memos) should not be empty
    readOn.get should not be Thread.currentThread
  }

  it should "measure by shaping until the table is read, and from the table after" in {
    val memos   = new ShapingMemos()
    val release = new CountDownLatch(1)
    val read    = table
    def measure = AsciiAdvanceTable.measuredBy(memos, font, AsciiAdvanceTable.WorthReadingAfter.toInt) {
      release.await(5, TimeUnit.SECONDS): Unit
      read
    }

    measure shouldBe None
    measure shouldBe None
    release.countDown()
    landed(memos) shouldBe Some(read)
    measure shouldBe Some(read)
  }

  it should "read each font's table once, however many measures cross the threshold together" in {
    val memos = new ShapingMemos()
    val reads = new AtomicInteger(0)
    val pool  = Executors.newFixedThreadPool(8)
    try
      val calls = (1 to 64).map(_ =>
        pool.submit(() =>
          AsciiAdvanceTable.measuredBy(memos, font, AsciiAdvanceTable.WorthReadingAfter.toInt) {
            reads.incrementAndGet(): Unit
            table
          }
        )
      )
      calls.foreach(_.get(5, TimeUnit.SECONDS))
      landed(memos) should not be empty
      reads.get shouldBe 1
    finally pool.shutdown()
  }

  it should "read nothing while the font has measured less than the threshold" in {
    val memos = new ShapingMemos()
    val reads = new AtomicInteger(0)

    AsciiAdvanceTable.measuredBy(memos, font, AsciiAdvanceTable.WorthReadingAfter.toInt - 1) {
      reads.incrementAndGet(): Unit
      table
    } shouldBe None
    Thread.sleep(50)

    reads.get shouldBe 0
    memos.asciiTables.get(font) shouldBe null
  }
