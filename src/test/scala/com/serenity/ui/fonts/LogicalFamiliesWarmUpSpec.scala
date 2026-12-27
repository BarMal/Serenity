package com.serenity.ui.fonts

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.DurationInt

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** On Linux, making the logical-family resolver asks fontconfig in four child processes, about 34 ms that sat between
  * the display state and the first frame. A GUI launch starts making it at once, beside the graphics set-up, and the
  * display state takes the finished resolver or waits for it (#2422).
  */
class LogicalFamiliesWarmUpSpec extends AnyFlatSpec with Matchers:

  private val resolver = new LogicalFontFamilies("Linux", Set("dejavu sans"), _ => Some("DejaVu Sans"))

  /** A resolver made once, on first use, as `LogicalFontFamilies.system` is, counting how often its making starts. */
  final private class Made(make: () => LogicalFontFamilies):
    val starts = new AtomicInteger(0)

    lazy val value: LogicalFontFamilies =
      starts.incrementAndGet()
      make()

  "Warming the resolver up" should "make it, so the display state finds it made" in {
    val made = Made(() => resolver)

    LogicalFontFamilies.warmUp(made.value).unsafeRunSync()

    made.starts.get shouldBe 1
    made.value should be theSameInstanceAs resolver
    made.starts.get shouldBe 1
  }

  it should "leave a use that arrives while it is making the resolver to wait for it, not make another" in {
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val made = Made { () =>
      started.countDown()
      release.await()
      resolver
    }

    val program = for
      warming <- LogicalFontFamilies.warmUp(made.value).start
      _       <- IO.blocking(started.await(5, java.util.concurrent.TimeUnit.SECONDS))
      use     <- IO.blocking(made.value).start
      _       <- IO.sleep(50.millis) >> IO(release.countDown())
      _       <- warming.joinWithNever.timeout(5.seconds)
      used    <- use.joinWithNever.timeout(5.seconds)
    yield
      used should be theSameInstanceAs resolver
      made.starts.get shouldBe 1

    program.unsafeRunSync()
  }

  it should "never fail itself, and leave a resolver that could not be made to fail at its use as it did before" in {
    val failure = new IllegalStateException("no resolver")
    val made    = Made(() => throw failure)

    noException should be thrownBy LogicalFontFamilies.warmUp(made.value).unsafeRunSync()

    val atUse = intercept[IllegalStateException](made.value)
    atUse should be theSameInstanceAs failure
    made.starts.get shouldBe 2
  }
