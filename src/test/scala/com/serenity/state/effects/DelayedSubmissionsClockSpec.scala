package com.serenity.state.effects

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import com.serenity.testkit.ManualDelayClock
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Debounced work on a clock a spec advances falls due when the clock passes its deadline, wherever the advance lands
  * against the waiting fiber's own steps: on a loaded runner a spec's advance can land after the fiber decided how long
  * to wait but before it began waiting.
  */
class DelayedSubmissionsClockSpec extends AnyFlatSpec with Matchers:

  private val Delay                = 300.millis
  private val analysis: Lane.Keyed = Lane.Keyed(LaneKey.Analysis, LanePolicy.SwitchLatest)

  /** `manual`, advanced past the deadline just as the waiting fiber begins its wait. */
  private def advancedAsTheWaitBegins(manual: ManualDelayClock): DelayClock =
    new DelayClock:
      def now: IO[FiniteDuration]                        = manual.now
      def sleepUntil(deadline: FiniteDuration): IO[Unit] = manual.advance(Delay) >> manual.sleepUntil(deadline)

  "A debounced job" should "fall due once the clock passes its deadline, though the advance landed as the wait began" in {
    val fell = (for
      manual  <- ManualDelayClock.create
      ran     <- Deferred[IO, Unit]
      delayed <- DelayedSubmissions.create((_, job) => job, advancedAsTheWaitBegins(manual))
      due <- delayed.run.background.use(_ =>
        delayed.schedule(analysis, Delay, ran.complete(()).void, None) >>
          ran.get.timeout(5.seconds).attempt.map(_.isRight)
      )
    yield due).unsafeRunSync()

    fell shouldBe true
  }

end DelayedSubmissionsClockSpec
