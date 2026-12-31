package com.serenity.ui.sdl

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.input.{InputRouter, PendingInput}
import com.serenity.keystroke.events.{Event, InsertChar}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}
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

  private def handler(events: Stream[IO, SdlEvent.Stamped]): SdlInputHandler =
    val router = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    SdlInputHandler(
      events,
      router,
      SdlInputTranslation.Settings(
        () => CellMetrics(8, 16, 13),
        () => CellMetrics(8, 16, 13),
        wheelScrollLines = () => 3
      )
    ).unsafeRunSync()

  "SdlInputHandler" should "hand over each batch of events as one batch of inputs, oldest first" in {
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
