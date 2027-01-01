package com.serenity.ui.sdl

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.config.{ChromeElement, SummonConfig}
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.{InputRouter, PendingInput}
import com.serenity.keystroke.events.{ChromeSummonPressed, Event, ImeCancelled, ImeComposing, InsertChar}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.state.models.CompositionClause
import com.serenity.ui.layout.CellMetrics
import fs2.{Chunk, Stream}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The handler turns the SDL event stream into what the input loop reads, in the batches the events arrived in; a batch
  * of keys is the shape `SdlKeyToSwapBenchmark.keystrokeBatches` feeds the loop, so replaying one is the same test as
  * the benchmark's input.
  */
class SdlInputHandlerSpec extends AnyFlatSpec with Matchers:

  private val Observed = 10.seconds

  private def stamped(event: SdlEvent): SdlEvent.Stamped = SdlEvent.Stamped(event, 0L)
  private def typed(text: String): SdlEvent.Stamped      = stamped(SdlEvent.TextInput(text))
  private def character(char: Char): KeyStrokeInfo =
    KeyStrokeInfo(InputKey.Character, Some(char), Set.empty)

  private def batches(groups: List[SdlEvent.Stamped]*): Stream[IO, SdlEvent.Stamped] =
    groups.map(group => Stream.chunk(Chunk.from(group))).reduce(_ ++ _)

  private def handler(
    events: Stream[IO, SdlEvent.Stamped],
    timings: SdlInputTimings = SdlInputTimings(FrameTimings(), () => 0L),
    router: InputRouter[IO, Event] = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
  ): SdlInputHandler =
    SdlInputHandler(
      events,
      router,
      SdlInputTranslation.Settings(
        () => CellMetrics(8, 16, 13),
        () => CellMetrics(8, 16, 13),
        wheelScrollLines = () => 3,
        SdlKeyGestures.Settings.of(router)
      ),
      timings
    ).unsafeRunSync()

  "SdlInputHandler" should "hand over a submitted event as an input, in a batch of its own" in {
    val event   = InsertChar('x')
    val subject = handler(Stream.sleep_[IO](300.millis))
    val program =
      for
        reading <- subject.inputBatches.compile.toList.start
        _       <- IO.sleep(50.millis) *> subject.submit(event)
        batches <- reading.joinWithNever
      yield batches
    program.unsafeRunTimed(Observed) shouldBe Some(List(Chunk(PendingInput.Ready(event))))
  }

  it should "hand over each batch of events as one batch of inputs, oldest first" in {
    val subject = handler(batches(List(typed("ab"), typed("c")), List(typed("d"))))

    subject.inputBatches.compile.toList.unsafeRunTimed(Observed) shouldBe Some(
      List(
        Chunk(
          PendingInput.Keystroke(character('a')),
          PendingInput.Keystroke(character('b')),
          PendingInput.Keystroke(character('c'))
        ),
        Chunk(PendingInput.Keystroke(character('d')))
      )
    )
  }

  it should "leave out a batch that produced no input" in {
    val quiet   = stamped(SdlEvent.Window(SdlEvent.WindowKind.Shown, 0, 0))
    val subject = handler(batches(List(quiet), List(typed("a"))))

    subject.inputBatches.compile.toList.unsafeRunTimed(Observed) shouldBe Some(
      List(Chunk(PendingInput.Keystroke(character('a'))))
    )
  }

  it should "keep the state of a held button or key across batches" in {
    val press   = stamped(SdlEvent.MouseButton(down = true, button = 1, clicks = 1, x = 8f, y = 16f))
    val motion  = stamped(SdlEvent.MouseMotion(16f, 16f, 8f, 0f))
    val subject = handler(batches(List(press), List(motion)))

    subject.inputBatches.compile.toList
      .unsafeRunTimed(Observed)
      .map(_.flatMap(_.toList).map(_.getClass.getSimpleName)) shouldBe Some(List("Ready", "Ready"))
    subject.eventStream.compile.toList.unsafeRunTimed(Observed).map(_.map(_.getClass.getSimpleName)) shouldBe
      Some(List("MousePress", "MouseDrag"))
  }

  it should "feed the typed keys through the router as the events they mean" in {
    val subject = handler(batches(List(typed("hi"))))

    subject.eventStream.compile.toList.unsafeRunTimed(Observed) shouldBe Some(List(InsertChar('h'), InsertChar('i')))
  }

  it should "offer the untranslated keystrokes on their own stream" in {
    val subject = handler(batches(List(typed("hi"))))

    subject.keyStrokeInfoStream.compile.toList.unsafeRunTimed(Observed) shouldBe
      Some(List(character('h'), character('i')))
  }

  it should "settle what an input method left open at the end of each batch" in {
    val composing = stamped(SdlEvent.TextEditing("ka", 2, 0))
    val dropped   = stamped(SdlEvent.TextEditing("", 0, 0))
    val subject   = handler(batches(List(composing), List(dropped)))

    subject.eventStream.compile.toList.unsafeRunTimed(Observed) shouldBe
      Some(List(ImeComposing("ka", List(CompositionClause(0, 2, false)), Some(2)), ImeCancelled))
  }

  it should "time each key from SDL's own stamp, and only the keys" in {
    val timings = FrameTimings(() => 50_000_000L)
    timings.keyLatency.setEnabled(true)
    val moved = SdlEvent.Stamped(SdlEvent.MouseMotion(16f, 16f, 8f, 0f), 1_000_000L)
    val keys = List(
      SdlEvent.Stamped(SdlEvent.TextInput("ab"), 3_000_000L),
      SdlEvent.Stamped(SdlEvent.TextInput("c"), 7_000_000L)
    )
    val subject =
      handler(batches(moved :: keys), SdlInputTimings(timings, sdlNanos = () => 9_000_000L))

    subject.inputBatches.compile.drain.unsafeRunTimed(Observed) shouldBe defined
    val pending = timings.keyLatency.pendingKeys
    pending.map(_.receivedAt) shouldBe Vector(44_000_000L, 44_000_000L, 48_000_000L)
    pending.map(_.dequeuedAt) shouldBe Vector.fill(3)(Some(50_000_000L))
  }

  it should "not read SDL's clock while nothing is being timed" in {
    val subject = handler(batches(List(typed("a"))), SdlInputTimings(FrameTimings(), () => fail("the clock was read")))
    subject.inputBatches.compile.toList.unsafeRunTimed(Observed).map(_.size) shouldBe Some(1)
  }

  it should "summon with the keys the router has now, not those it had when the window opened" in {
    val router  = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val chord   = SdlGolden("SDL_KMOD_LCTRL").toInt | SdlGolden("SDL_KMOD_LALT").toInt
    val pressed = SdlEvent.Key(down = true, repeat = false, scancode = 0, key = 's'.toInt, modifiers = chord)
    val subject = handler(batches(List(stamped(pressed))), router = router)

    router.setSummonConfig(SummonConfig(modifiers = Set(Modifier.Ctrl, Modifier.Alt))).unsafeRunSync()
    subject.eventStream.compile.toList.unsafeRunTimed(Observed) shouldBe
      Some(List(ChromeSummonPressed(ChromeElement.StatusBar)))
  }

  it should "end its streams when shutdown is requested while it waits for events" in {
    val subject = handler(Stream.never[IO])

    val program = (subject.inputBatches.compile.drain, IO.sleep(100.millis) >> subject.shutdown).parMapN((_, _) => ())

    program.unsafeRunTimed(Observed) should be(defined)
  }

  it should "end a stream that starts after shutdown" in {
    val subject = handler(Stream.never[IO])

    (subject.shutdown >> subject.eventStream.compile.drain).unsafeRunTimed(Observed) should be(defined)
  }

end SdlInputHandlerSpec
