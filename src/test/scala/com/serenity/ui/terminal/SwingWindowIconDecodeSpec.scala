package com.serenity.ui.terminal

import java.util.concurrent.{CountDownLatch, TimeUnit}

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The window icons are decoded while start-up carries on, so building the frame, which sets them, finds them ready
  * rather than reading the file on the way to the first frame.
  */
class SwingWindowIconDecodeSpec extends AnyFlatSpec with Matchers:

  "Decoding the window icons ahead" should "hand the decode to another thread and return without waiting for it" in {
    val release   = new CountDownLatch(1)
    val decoded   = new CountDownLatch(1)
    val caller    = Thread.currentThread()
    val decodedOn = new java.util.concurrent.atomic.AtomicReference[Thread]()
    SwingWindow
      .decodeIconsAhead {
        release.await(10, TimeUnit.SECONDS)
        decodedOn.set(Thread.currentThread())
        decoded.countDown()
      }
      .unsafeRunSync()
    val returnedFirst = decoded.getCount == 1
    release.countDown()
    (returnedFirst, decoded.await(10, TimeUnit.SECONDS), decodedOn.get ne caller) shouldBe ((true, true, true))
  }

  it should "leave the bundled icons decoded for the frame" in {
    SwingWindow.decodeIconsAhead(SwingWindow.applicationIconImages).unsafeRunSync()
    SwingWindow.applicationIconImages should not be empty
  }
