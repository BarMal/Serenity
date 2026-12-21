package com.serenity.ui.sdl

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.input.{InputHandler, InputRouter, PendingInput}
import com.serenity.keystroke.KeyStrokeInfo
import com.serenity.keystroke.events.Event
import fs2.{Chunk, Stream}

/** An [[InputHandler]] over the SDL event stream: what the events queued when the input loop asked become one batch,
  * translated by [[SdlInputTranslation]], with keystrokes left untranslated for the router as Swing's handler leaves
  * them. The events are for one reader, as `SdlEventHub.events` is.
  */
final class SdlInputHandler private (
    events: Stream[IO, SdlEvent.Stamped],
    router: InputRouter[IO, Event],
    settings: SdlInputTranslation.Settings,
    state: Ref[IO, SdlInputTranslation.State],
    stopped: Deferred[IO, Unit]
) extends InputHandler[IO]:

  override def inputBatches: Stream[IO, Chunk[PendingInput]] =
    events.chunks
      .evalMap(batch => state.modify(translated(_, batch)))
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
  ): (SdlInputTranslation.State, Chunk[PendingInput]) =
    val (end, inputs) = batch.foldLeft((start, Vector.empty[PendingInput])) {
      case ((current, taken), stamped) =>
        val (next, produced) = SdlInputTranslation.step(current, stamped.event, settings)
        (next, taken ++ produced)
    }
    (end, Chunk.from(inputs))

object SdlInputHandler:

  def apply(
    events: Stream[IO, SdlEvent.Stamped],
    router: InputRouter[IO, Event],
    settings: SdlInputTranslation.Settings
  ): IO[SdlInputHandler] =
    (Ref.of[IO, SdlInputTranslation.State](SdlInputTranslation.State.initial), Deferred[IO, Unit])
      .mapN(new SdlInputHandler(events, router, settings, _, _))
