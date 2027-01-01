package com.serenity.ui.tui

import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}

import scala.concurrent.duration.*

import cats.effect.std.Queue
import cats.effect.{FiberIO, IO, Ref}
import cats.syntax.all.*
import com.serenity.config.InputConfig
import com.serenity.input.{
  InputHandler,
  InputRouter,
  ModifierTapDetector,
  ModifierTapState,
  PendingInput,
  SystemClipboard
}
import com.serenity.keystroke.events.*
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import fs2.{Chunk, Stream}
import org.jline.terminal.Terminal
import org.jline.utils.NonBlockingReader

import TerminalInputDecoder.DecodedToken

/** [[InputHandler]] for TUI mode: decodes JLine's raw key input stream to the same [[KeyStrokeInfo]] / [[Event]]
  * vocabulary `SwingInputHandler` produces from AWT, so nothing downstream of the handler boundary (translators,
  * keymaps, `InputRouter`, reducers) needs to know it isn't looking at a Swing component.
  *
  * The byte-level decoding itself is [[TerminalInputDecoder]], a pure function -- this class is the effectful shell
  * around it: it owns the JLine read loop, the short ESC-disambiguation deadline, mouse-move/drag dedup (mirroring
  * `SwingInputHandler`'s latest-wins `MovementSlot`), routing bracketed-paste text through the existing paste event
  * path, and EOF-to-graceful-shutdown.
  */
final class TerminalInputHandler private (
    inputRouter: InputRouter[IO, Event],
    queue: Queue[IO, Option[TerminalInputHandler.QueuedInput]],
    readerFiber: FiberIO[Unit],
    disableModes: IO[Unit],
    focusCallback: AtomicReference[Option[Boolean => Unit]],
    metrics: TerminalInputMetrics,
    /** Whether [[TerminalInputHandler.create]] found the terminal capable of mouse tracking and actually enabled it
      * (#1532) -- `false` on a terminal degraded to bracketed-paste-only, e.g. Git Bash/mintty on Windows without
      * winpty. The handler has no status-line/log path of its own, so the caller (`TuiRuntime`) reads this to decide
      * whether to surface a one-time degradation message.
      */
    val mouseTrackingSupported: Boolean
) extends InputHandler[IO]:

  import TerminalInputHandler.QueuedInput

  /** Satisfies `AppRuntime.run`'s `registerFocusCallback: (Boolean => Unit) => Unit` capability for TUI mode (#1171):
    * the read loop's own decoding of `CSI I`/`CSI O` (terminal focus reporting, `CSI ?1004h`, enabled by
    * `TerminalShell`) invokes whatever is registered here, mirroring how the Swing window's focus listeners drive the
    * same capability in `Main`'s GUI wiring.
    */
  def registerFocusCallback(callback: Boolean => Unit): Unit = focusCallback.set(Some(callback))

  def keyStrokeInfoStream: Stream[IO, KeyStrokeInfo] =
    orderedInputStream.collect { case QueuedInput.Key(info) => info }

  def eventStream: Stream[IO, Event] =
    orderedInputStream.flatMap {
      case QueuedInput.Key(info)      => inputRouter.eventStream(Stream.emit(info))
      case QueuedInput.Direct(event)  => Stream.emit(event)
      case QueuedInput.Movement(slot) => Stream.eval(slot.claim).unNone
    }

  private def orderedInputStream: Stream[IO, QueuedInput] = Stream.fromQueueNoneTerminated(queue)

  override def inputBatches: Stream[IO, Chunk[PendingInput]] =
    Stream
      .repeatEval(queue.take.flatMap(first => queue.tryTakeN(None).map(first :: _)))
      .takeThrough(_.forall(_.isDefined))
      .evalMap(taken => taken.takeWhile(_.isDefined).flatten.traverse(pendingInput).map(_.flatten))
      .filter(_.nonEmpty)
      .map(Chunk.from)

  private def pendingInput(input: QueuedInput): IO[Option[PendingInput]] =
    input match
      case QueuedInput.Key(info)      => IO.pure(Some(PendingInput.Keystroke(info)))
      case QueuedInput.Direct(event)  => IO.pure(Some(PendingInput.Ready(event)))
      case QueuedInput.Movement(slot) => slot.claim.map(_.map(PendingInput.Ready(_)))

  def shutdown: IO[Unit] =
    readerFiber.cancel >> disableModes.attempt.void >> metrics.logSummary("shutdown") >> queue.offer(None)

object TerminalInputHandler:

  /** How long a lone `ESC` byte is held to see whether the rest of an escape sequence follows, before it is resolved to
    * a bare [[InputKey.Escape]]. 50ms is comfortably above the delay a real terminal introduces between the bytes of
    * one escape sequence (they arrive as a single burst from the pty), and comfortably below the gap a human perceives
    * as sluggish.
    *
    * It is only ever a limit on waiting. What decides the question is whether anything actually followed -- see
    * [[rawReadLoop]].
    */
  val EscDisambiguationDeadline: FiniteDuration = 50.millis

  private[tui] enum MovementKind:
    case Move, Drag

  sealed private trait MovementState
  final private case class AvailableMovement(event: MouseInputEvent) extends MovementState
  private case object ClaimedMovement                                extends MovementState

  /** Mirrors `SwingInputHandler`'s `MovementSlot`: only the latest move/drag of a burst is ever delivered, so a slow
    * consumer doesn't fall behind replaying stale mouse positions. The producer here is a single sequential read loop
    * (unlike Swing's concurrent AWT listeners), so a plain [[Ref]] update is enough -- no CAS retry loop is needed to
    * guard against concurrent producers.
    */
  final private[tui] class MovementSlot(val kind: MovementKind, initial: MouseInputEvent):
    private val state = Ref.unsafe[IO, MovementState](AvailableMovement(initial))

    def replace(event: MouseInputEvent): IO[Boolean] =
      state.modify {
        case AvailableMovement(_) => (AvailableMovement(event), true)
        case ClaimedMovement      => (ClaimedMovement, false)
      }

    def claim: IO[Option[MouseInputEvent]] =
      state.getAndSet(ClaimedMovement).map {
        case AvailableMovement(event) => Some(event)
        case ClaimedMovement          => None
      }

  sealed private[tui] trait QueuedInput

  private[tui] object QueuedInput:
    final case class Key(info: KeyStrokeInfo)     extends QueuedInput
    final case class Direct(event: Event)         extends QueuedInput
    final case class Movement(slot: MovementSlot) extends QueuedInput

  /** Enable SGR mouse reporting (clicks/drags via 1002, hover-tracking any-motion via 1003, extended coordinates via
    * 1006) and bracketed paste (2004). Sent once at handler creation; [[shutdown]] sends the matching disable sequences
    * so a quitting Serenity doesn't leave the user's regular shell reporting mouse events at it.
    *
    * The mouse-tracking sequences are skipped when `mouseTrackingSupported` is false (#1532): mintty over an MSYS pipe
    * (Git Bash on Windows without winpty -- the same non-pty condition [[rawReadLoop]]'s `READ_EXPIRED` doc describes)
    * needs a genuine pty to negotiate and emit mouse events back at all, so sending these into that environment can
    * never produce a mouse event in return -- it would only be an escape sequence the terminal silently swallows.
    * Bracketed paste is unaffected by that limitation and is always sent.
    */
  private def enableModes(terminal: Terminal, mouseTrackingSupported: Boolean): IO[Unit] =
    IO.blocking {
      val w             = terminal.writer()
      val mouseTracking = if mouseTrackingSupported then "\u001b[?1002h\u001b[?1003h\u001b[?1006h" else ""
      w.write(mouseTracking + "\u001b[?2004h")
      w.flush()
    }

  private def disableModes(terminal: Terminal, mouseTrackingSupported: Boolean): IO[Unit] =
    IO.blocking {
      val w             = terminal.writer()
      val mouseTracking = if mouseTrackingSupported then "\u001b[?1006l\u001b[?1003l\u001b[?1002l" else ""
      w.write("\u001b[?2004l" + mouseTracking)
      w.flush()
    }

  /** The capability signal [[create]] defaults to for `mouseTrackingSupported` (#1532): `System.console()` is `null`
    * whenever the JVM isn't attached to a real, interactive console, which is exactly the condition Git Bash/mintty on
    * Windows without winpty presents on stdin (the plain-MSYS-pipe quirk [[rawReadLoop]]'s `READ_EXPIRED` doc already
    * documents). Nothing in JLine's own `Terminal` API distinguishes that case from a genuine pty -- its capability
    * lookups (e.g. `hasMouseSupport`) are keyed off the terminfo entry for `$TERM`, which mintty sets regardless of
    * whether winpty is present -- so this JDK-level signal is used instead.
    */
  def defaultMouseTrackingSupported: Boolean = System.console() != null

  /** @param seedBytes
    *   bytes to treat as already-read input, decoded before anything the JLine reader delivers. [[TerminalShell]]'s
    *   startup keyboard-protocol negotiation (#1109) reads directly off the same underlying reader ahead of this
    *   handler's own loop; any bytes it read that turned out not to be part of the negotiation response -- a real
    *   keystroke that raced the negotiation, most likely -- are handed back here rather than silently dropped, so
    *   they're decoded exactly as if this loop had read them itself.
    */
  def create(
    terminal: Terminal,
    inputRouter: InputRouter[IO, Event],
    systemClipboard: SystemClipboard[IO],
    seedBytes: Array[Byte] = Array.emptyByteArray,
    wheelScrollLines: () => Int = () => InputConfig().wheelScrollLines,
    escDeadline: FiniteDuration = EscDisambiguationDeadline,
    readerOverride: Option[NonBlockingReader] = None,
    metrics: TerminalInputMetrics = TerminalInputMetrics.Disabled,
    mouseTrackingSupported: Boolean = defaultMouseTrackingSupported,
    beforeEachRead: IO[Unit] = IO.unit,
    readSource: Option[ReadGate => IO[Int]] = None
  ): IO[TerminalInputHandler] =
    for
      queue            <- Queue.unbounded[IO, Option[QueuedInput]]
      rawQueue         <- Queue.unbounded[IO, ReadOutcome]
      latestMovement   <- Ref.of[IO, Option[MovementSlot]](None)
      draggingButton   <- Ref.of[IO, Option[MouseButton]](None)
      remainder        <- Ref.of[IO, Array[Byte]](Array.emptyByteArray)
      modifierTapState <- Ref.of[IO, ModifierTapState](ModifierTapState.empty)
      focusCallback    <- IO(new AtomicReference[Option[Boolean => Unit]](None))
      _                <- enableModes(terminal, mouseTrackingSupported)
      // `readerOverride` lets a test drive the exact JLine reader in place of `terminal.reader()`, e.g. a non-tty pipe.
      reader   = readerOverride.getOrElse(terminal.reader())
      pumpRead = readSource.getOrElse((gate: ReadGate) => IO.interruptible(gate.read(reader)))
      // rawReadLoop runs on a dedicated fiber so the CE3 compute pool is never blocked waiting for the terminal;
      // `background` starts it uncancelably and cancels it whenever readLoop exits (naturally or via cancellation), so
      // a shutdown landing between the start and the clean-up cannot leave it, or the reader it parks, running.
      fiber <- rawReadLoop(pumpRead, rawQueue, escDeadline, metrics, beforeEachRead).background.surround {
        readLoop(
          rawQueue,
          queue,
          latestMovement,
          draggingButton,
          remainder,
          modifierTapState,
          systemClipboard,
          seedBytes,
          focusCallback,
          wheelScrollLines,
          metrics
        )
      }.start
    yield new TerminalInputHandler(
      inputRouter,
      queue,
      fiber,
      disableModes(terminal, mouseTrackingSupported),
      focusCallback,
      metrics,
      mouseTrackingSupported
    )

  /** The byte a terminal sends for the Escape key, and to introduce an escape sequence. */
  private val Escape: Int = 0x1b

  private[tui] enum ReadOutcome:
    case Bytes(value: Array[Byte])
    case Eof
    case Expired

  // U+FFFF is a Unicode noncharacter (permanently reserved, never a valid text codepoint). JLine's reader returns
  // this value when Backspace is pressed on Windows under git bash -- confirmed via runtime capture. Translate it to
  // the canonical DEL byte (0x7F) so the pure decoder maps it to InputKey.Backspace rather than inserting a ￿ glyph.
  private val JLineWindowsBackspace: Int = 0xffff

  private def toOutcome(read: Int): ReadOutcome =
    if read == NonBlockingReader.EOF then ReadOutcome.Eof
    else if read == NonBlockingReader.READ_EXPIRED then ReadOutcome.Expired
    else if read == JLineWindowsBackspace then ReadOutcome.Bytes(Array(0x7f.toByte))
    else ReadOutcome.Bytes(toUtf8Bytes(read))

  /** JLine's reader hands us decoded Unicode chars, one UTF-16 code unit per `read()`; the pure decoder works on UTF-8
    * bytes (so it stays testable with plain byte arrays, and so the same decoder could serve a raw byte stream too). A
    * char above ASCII is re-encoded to its full UTF-8 byte sequence here before joining the byte buffer, so a
    * multi-byte character never gets split across separate reads on our side.
    *
    * Also used by [[TerminalShell]]'s startup keyboard-protocol negotiation to re-encode any stray bytes it reads off
    * the same reader ahead of this handler's own loop (see `create`'s `seedBytes`).
    */
  private[tui] def toUtf8Bytes(ch: Int): Array[Byte] =
    if ch < 0x80 then Array(ch.toByte) else String.valueOf(ch.toChar).getBytes(StandardCharsets.UTF_8)

  /** Folds one `read()` into the outcomes it completes. JLine delivers a code point outside the BMP as two reads, a
    * high then a low surrogate, and each half encoded alone is not UTF-8, so the high half is held until the next read
    * decides whether it is the start of a pair. A half that never meets its partner is passed on as it always was.
    */
  private[tui] def surrogateStep(pendingHigh: Option[Char], read: Int): (List[ReadOutcome], Option[Char]) =
    val flushed = pendingHigh.toList.map(high => toOutcome(high.toInt))
    if read >= 0 && read <= 0xffff then
      val char = read.toChar
      pendingHigh match
        case Some(high) if Character.isLowSurrogate(char) =>
          (List(ReadOutcome.Bytes(new String(Array(high, char)).getBytes(StandardCharsets.UTF_8))), None)
        case _ if Character.isHighSurrogate(char) => (flushed, Some(char))
        case _                                    => (flushed :+ toOutcome(read), None)
    else (flushed :+ toOutcome(read), None)

  /** Tells whether the pump is blocked inside `reader.read()`. The count rises as a read is entered and again as it
    * returns, both on the reading thread itself, so it is odd exactly while a read is in flight and one value says both
    * whether and which read -- an unchanged odd count across two samples is the same read, parked throughout.
    */
  final private[tui] class ReadGate:
    private[tui] val transitions = new AtomicLong(0L)

    def read(reader: NonBlockingReader): Int =
      transitions.incrementAndGet()
      val next = reader.read()
      transitions.incrementAndGet()
      next

    def sample: IO[Long] = IO(transitions.get)

  private def parkedThroughout(first: Long, second: Long): Boolean = first == second && first % 2L == 1L

  /** Runs on a dedicated fiber; reads raw chars from the JLine reader as fast as they arrive and stuffs each one into
    * [[rawQueue]], so the CE3 compute pool is never blocked waiting for terminal I/O and the pty kernel buffer never
    * fills during a slow dispatch cycle. [[readLoop]] consumes from [[rawQueue]] and can safely use [[Queue.tryTake]]
    * for non-blocking drains without any risk of blocking the compute thread.
    *
    * Reading an `ESC` is the one moment the answer cannot wait: it either begins an escape sequence or is the Escape
    * key, and only the stream knows which. So after an `ESC` a [[ReadOutcome.Expired]] goes into [[rawQueue]] when
    * nothing follows within `escDeadline`, and the byte that did follow otherwise. That puts the evidence in the queue,
    * in order, where being slow to look at it cannot change what it says -- #1283's fix for the arrow-under-load race,
    * where letting the *consumer* race the remaining bytes against a timer turned `ESC` `[` `A` into Escape plus a
    * literal `[A` on a loaded machine.
    *
    * The deadline is a Cats-Effect timer, not JLine's `reader.read(timeout)`. `IO.sleep` is terminal-independent;
    * `NonBlockingReader.read(timeout)` is not -- on a non-tty stdin (git bash on Windows without winpty, whose stdin is
    * a plain MSYS pipe) it reports `READ_EXPIRED` even while the rest of the sequence is already available, which split
    * every arrow and kitty-Backspace back into Escape-plus-characters. (`ready()` cannot stand in for it either: the
    * POSIX and dumb-terminal readers never override it, so it is always false.) So an ever-running [[pump]] does only
    * plain, uninterrupted `reader.read()` into [[pumpQueue]], and the [[arbiter]] races the deadline against *taking*
    * the next pumped byte -- never against a real read. Losing that race therefore cannot lose a byte: it stays in
    * [[pumpQueue]] for the next take.
    *
    * What the timer alone cannot say is whether the pump has read yet. A pump that is late getting back to the reader
    * (the blocking pool is busy, the fiber is unscheduled) leaves bytes already in the terminal buffer that nothing has
    * pumped, and the deadline would read that silence as "nothing followed" (#1709). So `Expired` needs the pump to be
    * parked in the same `read()` at the half-way point and at the deadline ([[ReadGate]]). A `read()` entered while
    * input is buffered returns at once, so a read still blocked after half a deadline was entered with nothing
    * buffered; whatever arrived since is a byte that came after the `ESC`'s window, not one the pump failed to pick up.
    * The gate is cleared by the reading thread the instant `read()` returns, before the byte is enqueued, so a byte in
    * transit between `read()` and [[pumpQueue]] also counts as "not parked". If the pump was not parked throughout, the
    * arbiter gives it one more `escDeadline` to deliver before concluding Escape, which bounds the wait on a pump that
    * never comes back. What remains is the span between the OS making a byte readable and the reading thread running
    * the next instruction after `read()` returns, which only a whole-process pause or thread preemption inside it can
    * stretch to a deadline.
    */
  private def rawReadLoop(
    readSource: ReadGate => IO[Int],
    rawQueue: Queue[IO, ReadOutcome],
    escDeadline: FiniteDuration,
    metrics: TerminalInputMetrics,
    beforeEachRead: IO[Unit]
  ): IO[Unit] =
    Queue.unbounded[IO, ReadOutcome].flatMap { pumpQueue =>
      val gate = new ReadGate

      def offerOutcome(outcome: ReadOutcome): IO[Unit] =
        outcome match
          case ReadOutcome.Bytes(_) => metrics.recordCharsRead(1) >> pumpQueue.offer(outcome)
          case _                    => pumpQueue.offer(outcome)

      def pump(pendingHigh: Option[Char]): IO[Unit] =
        (beforeEachRead >> readSource(gate)).flatMap { read =>
          val (outcomes, nextPending) = surrogateStep(pendingHigh, read)
          outcomes.traverse_(offerOutcome) >> (if outcomes.contains(ReadOutcome.Eof) then IO.unit
                                               else pump(nextPending))
        }

      def forward(outcome: ReadOutcome): IO[Unit] =
        outcome match
          case ReadOutcome.Eof => rawQueue.offer(ReadOutcome.Eof)
          case ReadOutcome.Bytes(bs) if bs.length == 1 && bs(0) == Escape.toByte =>
            rawQueue.offer(outcome) >> awaitAfterEsc
          case _ => rawQueue.offer(outcome) >> arbiter

      def nextWithin(window: FiniteDuration): IO[Option[ReadOutcome]] =
        IO.race(IO.sleep(window), pumpQueue.take).map(_.toOption)

      def awaitAfterEsc: IO[Unit] =
        val firstHalf = escDeadline / 2
        nextWithin(firstHalf).flatMap {
          case Some(outcome) => forward(outcome)
          case None =>
            gate.sample.flatMap { atHalfway =>
              nextWithin(escDeadline - firstHalf).flatMap {
                case Some(outcome) => forward(outcome)
                case None =>
                  gate.sample.flatMap { atDeadline =>
                    if parkedThroughout(atHalfway, atDeadline) then concludeEscape
                    else nextWithin(escDeadline).flatMap(_.fold(concludeEscape)(forward))
                  }
              }
            }
        }

      // Last look before committing: a byte that landed exactly on the boundary still wins.
      def concludeEscape: IO[Unit] =
        pumpQueue.tryTake.flatMap {
          case Some(outcome) => forward(outcome)
          case None          => rawQueue.offer(ReadOutcome.Expired) >> arbiter
        }

      def arbiter: IO[Unit] = pumpQueue.take.flatMap(forward)

      pump(None).background.surround(arbiter)
    }

  private def readLoop(
    rawQueue: Queue[IO, ReadOutcome],
    queue: Queue[IO, Option[QueuedInput]],
    latestMovement: Ref[IO, Option[MovementSlot]],
    draggingButton: Ref[IO, Option[MouseButton]],
    remainder: Ref[IO, Array[Byte]],
    modifierTapState: Ref[IO, ModifierTapState],
    systemClipboard: SystemClipboard[IO],
    seedBytes: Array[Byte],
    focusCallback: AtomicReference[Option[Boolean => Unit]],
    wheelScrollLines: () => Int,
    metrics: TerminalInputMetrics
  ): IO[Unit] =

    def processTokens(tokens: List[DecodedToken]): IO[Unit] =
      tokens.traverse_(processToken)

    def processToken(token: DecodedToken): IO[Unit] = token match
      case DecodedToken.Key(info) =>
        modifierTapState.update(ModifierTapDetector.otherKeyPressed) >>
          latestMovement.set(None) >> queue.offer(Some(QueuedInput.Key(info))) >> metrics.recordKeysQueued(1)
      case DecodedToken.Text(text) =>
        modifierTapState.update(ModifierTapDetector.otherKeyPressed) >>
          latestMovement.set(None) >> queue.offer(Some(QueuedInput.Direct(InsertText(text))))
      case DecodedToken.Mouse(event) => enqueueMouse(event)
      case DecodedToken.WheelNotch(col, row, down) =>
        val lines  = wheelScrollLines()
        val scroll = MouseWheel(col, row, if down then lines else -lines)
        latestMovement.set(None) >> queue.offer(Some(QueuedInput.Direct(scroll)))
      case DecodedToken.Pasted(text) =>
        // The "paste event path": write the pasted text where a Ctrl+V paste would have left it, then emit the
        // same `Paste` event a hotkey would -- so multi-line pastes are inserted as one paste, not replayed as
        // individual keystrokes (which would fire hotkeys on embedded control characters).
        systemClipboard.writeText(text) >> latestMovement.set(None) >> queue.offer(Some(QueuedInput.Direct(Paste)))
      case DecodedToken.ModifierEdge(modifier, pressed) => processModifierEdge(modifier, pressed)
      case DecodedToken.FocusChanged(focused)           => IO(focusCallback.get().foreach(_.apply(focused)))

    // Drives ModifierTapDetector exactly as SwingInputHandler drives it over AWT modifier press/release events, so
    // `ctrl+ctrl`-style bindings behave identically in both input modes -- only reachable when the terminal answered
    // the kitty protocol's capability query (see TerminalInputDecoder.DecodedToken.ModifierEdge).
    def processModifierEdge(modifier: Modifier, pressed: Boolean): IO[Unit] =
      val now = IO.realTime.map(_.toMillis)
      if pressed then
        now.flatMap { atMillis =>
          modifierTapState.get.flatMap { state =>
            ModifierTapDetector.modifierPressed(state, modifier, atMillis) match
              case ModifierTapDetector.Outcome.Emit(next) =>
                modifierTapState.set(next) >> latestMovement.set(None) >>
                  queue.offer(Some(QueuedInput.Key(KeyStrokeInfo(bareModifierKey(modifier), None, Set.empty)))) >>
                  metrics.recordKeysQueued(1)
              case ModifierTapDetector.Outcome.Pending(next) => modifierTapState.set(next)
          }
        }
      else now.flatMap(atMillis => modifierTapState.update(ModifierTapDetector.modifierReleased(_, modifier, atMillis)))

    def bareModifierKey(modifier: Modifier): InputKey = modifier match
      case Modifier.Ctrl  => InputKey.Ctrl
      case Modifier.Alt   => InputKey.Alt
      case Modifier.Shift => InputKey.Shift
      case Modifier.Meta  => InputKey.Meta

    // A terminal reports only press and release, and the decoder reads a release as a click -- right for a press and
    // release in the same place, wrong for the release that ends a drag, where that click collapses the selection the
    // drag just made. AWT never delivers `mouseClicked` after a drag (`SwingInputHandler` listens for
    // `mousePressed`/`mouseClicked` and to no release at all), so the drag-ending release is dropped here and the two
    // shells behave the same way. A drag arms `draggingButton` and the release of that button disarms it; a press
    // deliberately does not, since no press can reach a terminal between a drag and its own release, and clearing on
    // one would make the gesture's state depend on unrelated reports.
    def enqueueMouse(event: MouseInputEvent): IO[Unit] = event match
      case m: MouseMove => enqueueMovement(MovementKind.Move, m)
      case d: MouseDrag => draggingButton.set(Some(d.button)) >> enqueueMovement(MovementKind.Drag, d)
      case click: MouseClick =>
        latestMovement.set(None) >> draggingButton.getAndUpdate(_.filterNot(_ == click.button)).flatMap {
          case Some(dragging) if dragging == click.button => IO.unit
          case _                                          => queue.offer(Some(QueuedInput.Direct(click)))
        }
      case other => latestMovement.set(None) >> queue.offer(Some(QueuedInput.Direct(other)))

    def enqueueMovement(kind: MovementKind, event: MouseInputEvent): IO[Unit] =
      latestMovement.get.flatMap {
        case Some(slot) if slot.kind == kind =>
          slot.replace(event).flatMap(replaced => if replaced then IO.unit else freshMovementSlot(kind, event))
        case _ => freshMovementSlot(kind, event)
      }

    def freshMovementSlot(kind: MovementKind, event: MouseInputEvent): IO[Unit] =
      val slot = new MovementSlot(kind, event)
      latestMovement.set(Some(slot)) >> queue.offer(Some(QueuedInput.Movement(slot)))

    def emitEof: IO[Unit] =
      queue.offer(Some(QueuedInput.Key(KeyStrokeInfo(InputKey.EOF, None, Set.empty)))) >> queue.offer(None)

    def appendAndDecode(buffer: Array[Byte]): IO[Unit] =
      val result = TerminalInputDecoder.decode(buffer)
      metrics.recordTokens(result.tokens.length) >> processTokens(result.tokens) >> remainder.set(result.remainder)

    // Drain any characters rawReadLoop has already buffered into rawQueue without blocking. After each blocking take,
    // the dedicated reader fiber (rawReadLoop) has likely raced ahead and queued the next burst of characters; pulling
    // them all here before yielding to the CE3 scheduler batches an entire burst into a single decode call, so fast
    // typing never leaves characters stranded in the queue for a full scheduler quantum.
    //
    // Stops at the first non-`Bytes` outcome and hands it back rather than dropping it: `tryTake` removes whatever it
    // inspects, so an `Eof` swallowed here would strand the stream open (the graceful shutdown never emitted, hanging
    // the consumer), and an `Expired` swallowed here would leave a held lone `ESC` unresolved, to later fuse with the
    // next byte into a spurious Alt-combo. The carried outcome is dispatched after the drained bytes decode, keeping
    // stream order intact.
    def drainAvailable(acc: Array[Byte]): IO[(Array[Byte], Option[ReadOutcome])] =
      rawQueue.tryTake.flatMap {
        case Some(ReadOutcome.Bytes(bs)) => drainAvailable(acc ++ bs)
        case Some(terminal)              => IO.pure((acc, Some(terminal)))
        case None                        => IO.pure((acc, None))
      }

    def finishOnEof: IO[Unit] =
      remainder.get.flatMap(pending => processTokens(TerminalInputDecoder.decodeFinal(pending))) >> emitEof

    // A lone `ESC` currently held as the remainder resolves to Escape once the reader reports nothing followed it.
    def resolveHeldEscape: IO[Unit] =
      remainder.get.flatMap { pending =>
        if pending.length == 1 && pending(0) == Escape.toByte then
          processTokens(TerminalInputDecoder.decodeFinal(pending)) >> remainder.set(Array.emptyByteArray)
        else IO.unit
      }

    // A lone `ESC` is Escape exactly when the reader reports that nothing followed it. Waiting is the reader's job;
    // this only has to read off what it found, which no amount of being late can change.
    def loop: IO[Unit] =
      rawQueue.take.flatMap {
        case ReadOutcome.Eof => finishOnEof
        case ReadOutcome.Bytes(bs) =>
          remainder.get.flatMap(pending => drainAvailable(pending ++ bs)).flatMap {
            case (buffer, carried) =>
              appendAndDecode(buffer) >> (carried match
                case Some(ReadOutcome.Eof)     => finishOnEof
                case Some(ReadOutcome.Expired) => resolveHeldEscape >> loop
                case _                         => loop)
          }
        case ReadOutcome.Expired => resolveHeldEscape >> loop
      }

    // Decode any bytes TerminalShell's startup negotiation read off this same reader but couldn't attribute to its
    // own response (see TerminalInputHandler.create's `seedBytes` doc) before starting the ordinary read loop, so
    // they're never silently lost.
    appendAndDecode(seedBytes) >> loop
