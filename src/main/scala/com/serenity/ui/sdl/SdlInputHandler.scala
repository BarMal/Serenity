package com.serenity.ui.sdl

import cats.effect.std.Queue
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.input.{InputHandler, InputRouter, PendingInput}
import com.serenity.keystroke.KeyStrokeInfo
import com.serenity.keystroke.events.Event
import fs2.{Chunk, Stream}

/** An [[InputHandler]] over the SDL event stream: what the events queued when the input loop asked become one batch,
  * translated by [[SdlInputTranslation]], with keystrokes left untranslated for the router as Swing's handler leaves
  * them. The events are for one reader, as `SdlEventHub.events` is. An event the application [[submit]]s, as a menu
  * would, joins them as an input of its own, and ends with them.
  */
final class SdlInputHandler private (
    events: Stream[IO, SdlEvent.Stamped],
    router: InputRouter[IO, Event],
    settings: SdlInputTranslation.Settings,
    timings: SdlInputTimings,
    state: Ref[IO, SdlInputTranslation.State],
    stopped: Deferred[IO, Unit],
    submitted: Queue[IO, Event]
) extends InputHandler[IO]:

  def submit(event: Event): IO[Unit] = submitted.offer(event)

  override def inputBatches: Stream[IO, Chunk[PendingInput]] =
    val fromSdl = events.chunks.evalMap(batch => state.modify(translated(_, batch)))
    val fromApplication = Stream
      .fromQueueUnterminated(submitted)
      .map(event => Vector(SdlInputTimings.Sent(PendingInput.Ready(event), timings.now)))
    fromSdl
      .mergeHaltL(fromApplication)
      .evalTap(sent => IO(timings.taken(sent)))
      .map(sent => Chunk.from(sent.map(_.input)))
      .filter(_.nonEmpty)
      .interruptWhen(stopped.get.attempt)

  def keyStrokeInfoStream: Stream[IO, KeyStrokeInfo] =
    inputBatches.flatMap(Stream.chunk).collect { case PendingInput.Keystroke(info) => info }

  def eventStream: Stream[IO, Event] =
    inputBatches.flatMap(Stream.chunk).flatMap {
      case PendingInput.Keystroke(info) => router.eventStream(Stream.emit(info))
      case PendingInput.Ready(event)    => Stream.emit(event)
    }

  def shutdown: IO[Unit] = stopped.complete(()).void

  private def translated(
    start: SdlInputTranslation.State,
    batch: Chunk[SdlEvent.Stamped]
  ): (SdlInputTranslation.State, Vector[SdlInputTimings.Sent]) =
    val (reached, inputs) = batch.foldLeft((start, Vector.empty[SdlInputTimings.Sent])) {
      case ((current, taken), stamped) =>
        val (next, produced) = SdlInputTranslation.step(current, stamped, settings)
        (next, taken ++ produced.map(SdlInputTimings.Sent(_, stamped.timestampNanos)))
    }
    val (settled, owed) = SdlInputTranslation.settle(reached)
    val at              = batch.last.fold(0L)(_.timestampNanos)
    (settled, inputs ++ owed.map(SdlInputTimings.Sent(_, at)))

object SdlInputHandler:

  def apply(
    events: Stream[IO, SdlEvent.Stamped],
    router: InputRouter[IO, Event],
    settings: SdlInputTranslation.Settings,
    timings: SdlInputTimings
  ): IO[SdlInputHandler] =
    (
      Ref.of[IO, SdlInputTranslation.State](SdlInputTranslation.State.initial),
      Deferred[IO, Unit],
      Queue.unbounded[IO, Event]
    )
      .mapN(new SdlInputHandler(events, router, settings, timings, _, _, _))
