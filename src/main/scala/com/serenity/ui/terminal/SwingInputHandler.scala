package com.serenity.ui.terminal

import java.awt.event.*
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import javax.swing.KeyStroke

import cats.effect.Async
import cats.syntax.all.*
import com.serenity.config.InputConfig
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.{
  ImeDiagnostics,
  InputHandler,
  InputRouter,
  ModifierTapDetector,
  ModifierTapState,
  PendingInput,
  SummonChordTracker,
  WheelAxis,
  WheelScrollAccumulator,
  WheelScrollState
}
import com.serenity.keystroke.events.*
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.ui.layout.CellMetrics
import fs2.{Chunk, Stream}

/** Bridges AWT keyboard and mouse events on a Swing component to the input pipeline.
  *
  * KEY_TYPED is used for printable characters (correct for keyboard-layout-aware input). KEY_PRESSED is used for
  * navigation/function keys and Ctrl+letter combinations. Mouse clicks are converted from pixel coords to cell coords
  * via CellMetrics.
  */
class SwingInputHandler[F[_] : Async, E <: Event](
    component: java.awt.Component,
    inputRouter: InputRouter[F, E],
    metrics: () => CellMetrics,
    uiMetrics: () => CellMetrics,
    wheelScrollLines: () => Int = () => InputConfig().wheelScrollLines,
    frameTimings: FrameTimings = FrameTimings(),
    imeDiagnostics: Option[ImeDiagnostics.Sink] = None,
    summonReleaseTimer: (() => Unit) => SummonReleaseTimer = SummonReleaseTimer.swing
) extends InputHandler[F]:

  def this(component: java.awt.Component, inputRouter: InputRouter[F, E], metrics: () => CellMetrics) =
    this(component, inputRouter, metrics, metrics)

  private enum MovementKind:
    case Move, Drag

  sealed private trait MovementState
  final private case class AvailableMovement(event: Event) extends MovementState
  private case object ClaimedMovement                      extends MovementState

  private class MovementSlot(val kind: MovementKind, event: Event):
    private val state = new AtomicReference[MovementState](AvailableMovement(event))

    def replace(event: Event): Boolean =
      def loop(current: MovementState): Boolean = current match
        case available: AvailableMovement =>
          if state.compareAndSet(available, AvailableMovement(event)) then true
          else loop(state.get())
        case ClaimedMovement => false
      loop(state.get())

    def claim: Option[Event] =
      state.getAndSet(ClaimedMovement) match
        case AvailableMovement(event) => Some(event)
        case ClaimedMovement          => None

  sealed private trait QueuedInput
  final private case class QueuedKey(info: KeyStrokeInfo)     extends QueuedInput
  final private case class QueuedMouse(event: Event)          extends QueuedInput
  final private case class QueuedRaw(event: Event)            extends QueuedInput
  final private case class QueuedMovement(slot: MovementSlot) extends QueuedInput
  private case object QueuedShutdown                          extends QueuedInput

  /** Lock-free queue plus the compare-and-set fields below stand in for `Ref[IO, A]`/an FS2 queue at the one boundary
    * where they can't apply: every AWT listener registered further down (`KeyAdapter`, `MouseAdapter`,
    * `MouseMotionAdapter`, the wheel listener) fires synchronously on Swing's Event Dispatch Thread, entirely outside
    * any `F`/`IO` fiber -- there is no running effect to `Ref.update` inside, and forcing an `IO` from the EDT to reach
    * one would block repaints and further input on that update completing. `enqueue`/`enqueueMovement`/
    * `enqueueNonMovement`/`awaitEnqueues` are therefore plain CAS loops over `java.util.concurrent` primitives, called
    * directly from the EDT; `keyStrokeInfoStream`/`eventStream`/`shutdown` -- the only `F[_]`-effectful members here --
    * only ever drain this queue from the outside, and that is where `IO` resumes (issue #1452).
    */
  private val inputQueue         = new ConcurrentLinkedQueue[QueuedInput]()
  private val waitingReader      = new AtomicReference[Option[() => Unit]](None)
  private val latestMovement     = new AtomicReference[Option[MovementSlot]](None)
  private val enqueuesInFlight   = new AtomicInteger(0)
  private val shutdownFlag       = new AtomicBoolean(false)
  private val pendingModifierTap = new AtomicReference[ModifierTapState](ModifierTapState.empty)
  private val pressSeries        = new AtomicReference(PressSeries.empty)
  private val wheelRemainder     = new AtomicReference[WheelScrollState](WheelScrollState.empty)
  private val lastKeyPress       = new AtomicReference[Option[(KeyStroke, Long)]](None)
  private val summonState        = new AtomicReference[SummonChordTracker.State](SummonChordTracker.State.empty)

  private val summonReleases = summonReleaseTimer(() => applySummon(SummonChordTracker.flushed))

  /** The last key press this handler queued and when it arrived, for [[MenuActivationGuard]]. The arrival time is read
    * from the clock here rather than from `KeyEvent.getWhen`, whose time base the platform decides.
    */
  def lastPressed: Option[(KeyStroke, Long)] = lastKeyPress.get()

  /** Queues an event from outside the AWT listeners, in order with the keys and clicks already queued. */
  def submit(event: Event): Unit = enqueueRaw(event)

  /** Queues what an input-method event stands for, in order with the keys and clicks already queued. */
  def submitInputMethodEvent(event: java.awt.event.InputMethodEvent): Unit =
    ImeEventTranslation.fromInputMethodEvent(event).foreach(submit)

  /** Queues one typed character exactly as `keyTyped` does, for the start-up probe (#2420), which has no window focus
    * to type into. It runs on the caller's thread, so the trace sees no event-thread hop.
    */
  def submitTypedChar(char: Char): Unit =
    submitKey(KeyStrokeInfo(InputKey.Character, Some(char), Set.empty))

  /** Queues one key press the same way, for the renderer trial (#2618). */
  def submitKey(info: KeyStrokeInfo): Unit =
    enqueueKey(info, System.currentTimeMillis())

  private def enqueueKey(info: KeyStrokeInfo, whenMillis: Long): Unit =
    frameTimings.keyLatency.keyReceived(whenMillis)
    enqueue(QueuedKey(info))
    frameTimings.keyLatency.keyEnqueued()

  private def enqueueMouse(event: Event): Unit =
    enqueue(QueuedMouse(event))

  private def enqueueRaw(event: Event): Unit =
    enqueue(QueuedRaw(event))

  /** Cursor-peek prototype: raw bare-modifier press/release and non-modifier-key-pressed signals. Dropped here while
    * the prototype is off, so a key press costs no dispatch of its own (#1845); `AppEventReducer` still decides what
    * they do once it is on. See `GlobalAppEvent.scala`'s `CursorPeekModifierPressed`/`CursorPeekModifierReleased`/
    * `CursorPeekOtherKeyPressed`.
    */
  private def enqueueCursorPeek(event: Event): Unit =
    if inputRouter.cursorPeekEnabled then enqueueRaw(event)

  private def enqueue(input: QueuedInput): Unit =
    if !shutdownFlag.get() then
      frameTimings.inputArrived()
      enqueuesInFlight.incrementAndGet()
      if !shutdownFlag.get() then
        input match
          case QueuedMouse(event: MouseMove) => enqueueMovement(MovementKind.Move, event)
          case QueuedMouse(event: MouseDrag) => enqueueMovement(MovementKind.Drag, event)
          case _                             => enqueueNonMovement(input)
      val _ = enqueuesInFlight.decrementAndGet()

  private def enqueueMovement(kind: MovementKind, event: Event): Unit =
    def loop(): Unit =
      latestMovement.get() match
        case Some(slot) if slot.kind == kind && slot.replace(event) => ()
        case current =>
          val replacement = new MovementSlot(kind, event)
          if latestMovement.compareAndSet(current, Some(replacement)) then offer(QueuedMovement(replacement))
          else loop()
    loop()

  private def enqueueNonMovement(input: QueuedInput): Unit =
    latestMovement.set(None)
    offer(input)

  private def offer(input: QueuedInput): Unit =
    val _ = inputQueue.offer(input)
    wakeReader()

  private def wakeReader(): Unit = waitingReader.getAndSet(None).foreach(_())

  /** Waits out any `enqueue` call the EDT is mid-way through when `shutdown` runs, so `shutdown` never offers
    * `QueuedShutdown` while a straggling enqueue could still land behind it. Left as a tight spin rather than a
    * sleep-based backoff: the window it waits on is just the handful of CAS/queue operations inside `enqueue`, so it
    * clears in well under a microsecond in practice, and `Thread.sleep`'s coarser granularity (millisecond-scale even
    * for the shortest sleep) would only add latency to every `shutdown` call for no corresponding benefit.
    */
  @annotation.tailrec
  private def awaitEnqueues(): Unit =
    if enqueuesInFlight.get() != 0 then
      Thread.onSpinWait()
      awaitEnqueues()

  component.addKeyListener(new KeyAdapter:
    override def keyTyped(e: KeyEvent): Unit =
      imeDiagnostics.foreach(_(AwtImeDiagnostics.describe(e, System.currentTimeMillis())))
      if !swallowedForSummon() then translateTyped(e).foreach(enqueueKey(_, e.getWhen))
    override def keyPressed(e: KeyEvent): Unit =
      lastKeyPress.set(Some((KeyStroke.getKeyStrokeForEvent(e), System.currentTimeMillis)))
      val consumed = trackSummon(
        SummonChordTracker.pressed(
          _,
          inputRouter.summonConfig,
          SummonKeys.rawKey(e),
          SummonKeys.modifiersOf(e),
          e.getWhen
        )
      )
      if !consumed then
        translatePressed(e).foreach(enqueueKey(_, e.getWhen))
        modifierOf(e).foreach((_, modifier) => enqueueCursorPeek(CursorPeekModifierPressed(modifier, e.getWhen)))
    override def keyReleased(e: KeyEvent): Unit =
      applySummon(SummonChordTracker.released(_, inputRouter.summonConfig, SummonKeys.rawKey(e), e.getWhen))
      translateModifierReleased(e)
      modifierOf(e).foreach((_, modifier) => enqueueCursorPeek(CursorPeekModifierReleased(modifier, e.getWhen))))

  // The platform's input method reports through the listener and asks through the requests (#2008): a commit and the
  // pre-edit reach the pipeline as events, in order with the keys. Diagnostics only observe.
  component.addInputMethodListener(
    new InputMethodListener:
      override def inputMethodTextChanged(e: InputMethodEvent): Unit =
        imeDiagnostics.foreach(_(AwtImeDiagnostics.describe(e, System.currentTimeMillis())))
        submitInputMethodEvent(e)
        e.consume()
      override def caretPositionChanged(e: InputMethodEvent): Unit =
        imeDiagnostics.foreach(_(AwtImeDiagnostics.describe(e, System.currentTimeMillis())))
        e.consume()
  )
  component match
    case host: ImeRequestsHost =>
      host.installInputMethodRequests(
        ImeRequests.forComponent(component, () => host.caretBounds, imeDiagnostics.getOrElse(_ => ()))
      )
    case _ => ()

  // A summon chord is held, so a window that loses focus (Alt+Tab, say) never sees the release.
  component.addFocusListener(
    new FocusAdapter:
      override def focusLost(e: FocusEvent): Unit =
        applySummon(SummonChordTracker.reset)
  )

  /** Applies a step of the summon tracker, sends what it signalled in order with the rest of the input, and answers
    * whether the key was the chord's, and so is kept from typing or reaching a hotkey.
    */
  private def trackSummon(step: SummonChordTracker.State => SummonChordTracker.Result): Boolean =
    val result = step(summonState.get())
    summonState.set(result.state)
    result.signals.foreach(signal => enqueueRaw(summonEvent(signal)))
    if result.state.pendingRelease.nonEmpty then summonReleases.restart()
    result.consumed

  private def applySummon(step: SummonChordTracker.State => SummonChordTracker.Result): Unit =
    val _ = trackSummon(step)

  private def swallowedForSummon(): Boolean =
    val (next, swallowed) = SummonChordTracker.typed(summonState.get())
    summonState.set(next)
    swallowed

  private def summonEvent(signal: SummonChordTracker.Signal): Event =
    signal match
      case SummonChordTracker.Signal.Held(element)     => ChromeSummonPressed(element)
      case SummonChordTracker.Signal.Released(element) => ChromeSummonReleased(element)
      case SummonChordTracker.Signal.Locked            => ChromeSummonLocked

  // AWT reports a wheel notch as one "unit scroll" of `getScrollAmount` units; the platform's own amount is a system
  // preference this setting stands in for, so a notch is `wheelScrollLines` lines whatever the OS says. A block scroll
  // notch is a page, as Swing's own scroll panes treat it. Trackpads report fractions of a notch through the precise
  // rotation alone, so those are summed across events until they make a whole notch (issue #1796).
  //
  // Horizontal scroll gestures (issue #1568): AWT's `MouseWheelEvent` has no separate horizontal-delta channel of its
  // own, so shift-held is the convention this handler uses to tell a horizontal gesture (shift+wheel, or however a
  // given trackpad driver surfaces two-finger horizontal scrolling through the same event) apart from an ordinary
  // vertical one -- the same convention most editors already use for a plain scroll wheel.
  component.addMouseWheelListener((e: MouseWheelEvent) =>
    val axis = if e.isShiftDown then WheelAxis.Horizontal else WheelAxis.Vertical
    val step = WheelScrollAccumulator.accumulate(wheelRemainder.get, axis, e.getPreciseWheelRotation)
    wheelRemainder.set(step.state)
    if step.notches != 0 then
      val amount = math.abs(step.notches) * linesPerNotch(e, axis)
      val event: Event = axis match
        case WheelAxis.Horizontal => if step.notches > 0 then ScrollRight(amount) else ScrollLeft(amount)
        case WheelAxis.Vertical =>
          val pointer = buildMouseEvent(e, metrics())
          MouseWheel(
            pointer.col,
            pointer.row,
            if step.notches > 0 then amount else -amount,
            pixelX = pointer.pixelX,
            pixelY = pointer.pixelY,
            shiftDown = pointer.shiftDown
          )
      enqueueRaw(event)
  )

  private def linesPerNotch(e: MouseWheelEvent, axis: WheelAxis): Int =
    if e.getScrollType == MouseWheelEvent.WHEEL_BLOCK_SCROLL then
      val currentMetrics = metrics()
      val page = axis match
        case WheelAxis.Vertical   => currentMetrics.toRow(component.getHeight)
        case WheelAxis.Horizontal => currentMetrics.toCol(component.getWidth)
      math.max(1, page)
    else wheelScrollLines()

  private def multiClickIntervalMillis: Long =
    component.getToolkit.getDesktopProperty("awt.multiClickInterval") match
      case millis: Integer => millis.longValue
      case _               => 500L

  component.addMouseListener(
    new MouseAdapter:
      override def mousePressed(e: MouseEvent): Unit =
        val currentMetrics = metrics()
        val pos            = buildMouseEvent(e, currentMetrics)
        val press          = PressSeries.Press(e.getButton, e.getX, e.getY, e.getWhen)
        val series =
          pressSeries.updateAndGet(PressSeries.pressed(_, press, e.getClickCount, multiClickIntervalMillis))
        enqueueMouse(
          MousePress(
            pos.col,
            pos.row,
            pixelX = pos.pixelX,
            pixelY = pos.pixelY,
            shiftDown = pos.shiftDown,
            button = mouseButton(e),
            clickCount = series.clickCount(e.getButton, e.getClickCount)
          )
        )

      override def mouseClicked(e: MouseEvent): Unit =
        val currentMetrics = metrics()
        val pos            = buildMouseEvent(e, currentMetrics)
        enqueueMouse(
          MouseClick(
            pos.col,
            pos.row,
            pixelX = pos.pixelX,
            pixelY = pos.pixelY,
            clickCount = pressSeries.get.clickCount(e.getButton, e.getClickCount),
            shiftDown = pos.shiftDown,
            button = mouseButton(e),
            renderMetrics = Some(MouseRenderMetrics(currentMetrics, uiMetrics()))
          )
        )
  )

  component.addMouseMotionListener(
    new MouseMotionAdapter:
      override def mouseMoved(e: MouseEvent): Unit =
        val pos = buildMouseEvent(e, metrics())
        enqueueMouse(
          MouseMove(
            pos.col,
            pos.row,
            pixelX = pos.pixelX,
            pixelY = pos.pixelY,
            shiftDown = pos.shiftDown
          )
        )

      override def mouseDragged(e: MouseEvent): Unit =
        val pos = buildMouseEvent(e, metrics())
        enqueueMouse(
          MouseDrag(
            pos.col,
            pos.row,
            pixelX = pos.pixelX,
            pixelY = pos.pixelY,
            shiftDown = pos.shiftDown,
            button = dragButton(e)
          )
        )
  )

  def keyStrokeInfoStream: Stream[F, KeyStrokeInfo] =
    orderedInputStream.collect { case QueuedKey(info) => info }

  def eventStream: Stream[F, Event] =
    orderedInputStream.flatMap {
      case QueuedKey(info)      => inputRouter.eventStream(Stream.emit(info))
      case QueuedMouse(event)   => Stream.emit(event)
      case QueuedRaw(event)     => Stream.emit(event)
      case QueuedMovement(slot) => Stream.emits(slot.claim.toList)
      case QueuedShutdown       => Stream.empty
    }

  private def orderedInputStream: Stream[F, QueuedInput] =
    Stream.eval(Async[F].delay(shutdownFlag.get())).flatMap {
      case true  => Stream.empty
      case false => Stream.repeatEval(takeInput).takeWhile(_ != QueuedShutdown)
    }

  private def takeInput: F[QueuedInput] =
    Async[F].delay(Option(inputQueue.poll())).flatMap(_.fold(awaitInput >> takeInput)(_.pure[F]))

  /** Waits for input without holding a thread, so the listener that queues some resumes the reader directly. The reader
    * says it is waiting before it looks at the queue again, and a listener queues before it looks for a reader, so one
    * of them always sees the other. For one reader at a time.
    */
  private def awaitInput: F[Unit] =
    Async[F].async { resume =>
      Async[F].delay {
        waitingReader.set(Some(() => resume(Right(()))))
        if !inputQueue.isEmpty then wakeReader()
        Some(Async[F].delay(waitingReader.set(None)))
      }
    }

  override def inputBatches: Stream[F, Chunk[PendingInput]] =
    Stream.eval(Async[F].delay(shutdownFlag.get())).flatMap {
      case true => Stream.empty
      case false =>
        Stream
          .repeatEval(takeBatch)
          .takeThrough(batch => !batch.contains(QueuedShutdown))
          .evalMap(batch => Async[F].delay { traceDequeuedKeys(batch); Chunk.from(batch.flatMap(pendingInput)) })
          .filter(_.nonEmpty)
    }

  private def takeBatch: F[Vector[QueuedInput]] =
    takeInput.flatMap(first => Async[F].delay(drainAfter(Vector(first))))

  @annotation.tailrec
  private def drainAfter(taken: Vector[QueuedInput]): Vector[QueuedInput] =
    if taken.lastOption.contains(QueuedShutdown) then taken
    else
      Option(inputQueue.poll()) match
        case Some(next) => drainAfter(taken :+ next)
        case None       => taken

  private def traceDequeuedKeys(batch: Vector[QueuedInput]): Unit =
    if frameTimings.keyLatency.isEnabled then
      frameTimings.keyLatency.keysDequeued(batch.count {
        case QueuedKey(_) => true
        case _            => false
      })

  private def pendingInput(input: QueuedInput): Option[PendingInput] =
    input match
      case QueuedKey(info)      => Some(PendingInput.Keystroke(info))
      case QueuedMouse(event)   => Some(PendingInput.Ready(event))
      case QueuedRaw(event)     => Some(PendingInput.Ready(event))
      case QueuedMovement(slot) => slot.claim.map(PendingInput.Ready(_))
      case QueuedShutdown       => None

  /** Cell coordinates and shared fields (pixel position, shift state) common to every mouse event, converted from a raw
    * AWT MouseEvent via the current CellMetrics.
    */
  final private case class MouseCellPosition(
      col: Int,
      row: Int,
      pixelX: Option[Int],
      pixelY: Option[Int],
      shiftDown: Boolean
  )

  private def buildMouseEvent(e: MouseEvent, currentMetrics: CellMetrics): MouseCellPosition =
    MouseCellPosition(
      col = currentMetrics.toCol(e.getX),
      row = currentMetrics.toRow(e.getY),
      pixelX = Some(e.getX),
      pixelY = Some(e.getY),
      shiftDown = e.isShiftDown
    )

  private def mouseButton(e: MouseEvent): MouseButton =
    e.getButton match
      case MouseEvent.BUTTON1 => MouseButton.Primary
      case MouseEvent.BUTTON2 => MouseButton.Middle
      case MouseEvent.BUTTON3 => MouseButton.Secondary
      case _                  => MouseButton.Other

  private def dragButton(e: MouseEvent): MouseButton =
    val modifiers = e.getModifiersEx
    if (modifiers & InputEvent.BUTTON1_DOWN_MASK) != 0 then MouseButton.Primary
    else if (modifiers & InputEvent.BUTTON2_DOWN_MASK) != 0 then MouseButton.Middle
    else if (modifiers & InputEvent.BUTTON3_DOWN_MASK) != 0 then MouseButton.Secondary
    else MouseButton.Other

  def shutdown: F[Unit] =
    Async[F].blocking {
      if shutdownFlag.compareAndSet(false, true) then
        awaitEnqueues()
        latestMovement.set(None)
        offer(QueuedShutdown)
    }

  private def mods(e: KeyEvent): Set[Modifier] =
    Set(
      Option.when(e.isControlDown)(Modifier.Ctrl),
      Option.when(e.isAltDown)(Modifier.Alt),
      Option.when(e.isShiftDown)(Modifier.Shift),
      Option.when(e.isMetaDown)(Modifier.Meta)
    ).flatten

  private def translateTyped(e: KeyEvent): Option[KeyStrokeInfo] =
    val char = e.getKeyChar
    if !e.isControlDown && !e.isMetaDown && char != KeyEvent.CHAR_UNDEFINED && !Character.isISOControl(char) then
      Some(KeyStrokeInfo(InputKey.Character, Some(char), Set.empty))
    else None

  /** Shift+Alt without AltGr, reported as a chord from KEY_PRESSED in addition to the character KEY_TYPED delivers.
    * [[InputRouterImpl]] drops that character only when a hotkey took the chord, so macOS Option+Shift glyphs still
    * type.
    */
  private def isAltShiftChord(e: KeyEvent): Boolean =
    e.isAltDown && e.isShiftDown && !e.isAltGraphDown && !e.isControlDown && !e.isMetaDown

  private def translatePressed(e: KeyEvent): Option[KeyStrokeInfo] =
    import KeyEvent.*
    translateModifierPressed(e) match
      case Some(info)               => Some(info)
      case None if isModifierKey(e) => None
      case None =>
        pendingModifierTap.set(ModifierTapDetector.otherKeyPressed(pendingModifierTap.get))
        enqueueCursorPeek(CursorPeekOtherKeyPressed)
        val m = mods(e)
        e.getKeyCode match
          case VK_UP         => Some(KeyStrokeInfo(InputKey.ArrowUp, None, m))
          case VK_DOWN       => Some(KeyStrokeInfo(InputKey.ArrowDown, None, m))
          case VK_LEFT       => Some(KeyStrokeInfo(InputKey.ArrowLeft, None, m))
          case VK_RIGHT      => Some(KeyStrokeInfo(InputKey.ArrowRight, None, m))
          case VK_BACK_SPACE => Some(KeyStrokeInfo(InputKey.Backspace, None, m))
          case VK_DELETE     => Some(KeyStrokeInfo(InputKey.Delete, None, m))
          case VK_ENTER      => Some(KeyStrokeInfo(InputKey.Enter, None, m))
          case VK_TAB        =>
            // Shift is encoded as ReverseTab; strip it from modifiers so translators only see Ctrl/Alt when
            // deciding between NextTab / ReverseTab-driven actions etc.
            val tabMods = m - Modifier.Shift
            if e.isShiftDown then Some(KeyStrokeInfo(InputKey.ReverseTab, None, tabMods))
            else Some(KeyStrokeInfo(InputKey.Tab, None, tabMods))
          case VK_ESCAPE                                   => Some(KeyStrokeInfo(InputKey.Escape, None, m))
          case VK_HOME                                     => Some(KeyStrokeInfo(InputKey.Home, None, m))
          case VK_END                                      => Some(KeyStrokeInfo(InputKey.End, None, m))
          case VK_PAGE_UP                                  => Some(KeyStrokeInfo(InputKey.PageUp, None, m))
          case VK_PAGE_DOWN                                => Some(KeyStrokeInfo(InputKey.PageDown, None, m))
          case VK_F1                                       => Some(KeyStrokeInfo(InputKey.F1, None, m))
          case VK_F2                                       => Some(KeyStrokeInfo(InputKey.F2, None, m))
          case VK_F3                                       => Some(KeyStrokeInfo(InputKey.F3, None, m))
          case VK_F4                                       => Some(KeyStrokeInfo(InputKey.F4, None, m))
          case VK_F5                                       => Some(KeyStrokeInfo(InputKey.F5, None, m))
          case VK_F6                                       => Some(KeyStrokeInfo(InputKey.F6, None, m))
          case VK_F7                                       => Some(KeyStrokeInfo(InputKey.F7, None, m))
          case VK_F8                                       => Some(KeyStrokeInfo(InputKey.F8, None, m))
          case VK_F9                                       => Some(KeyStrokeInfo(InputKey.F9, None, m))
          case VK_F10                                      => Some(KeyStrokeInfo(InputKey.F10, None, m))
          case VK_F11                                      => Some(KeyStrokeInfo(InputKey.F11, None, m))
          case VK_F12                                      => Some(KeyStrokeInfo(InputKey.F12, None, m))
          case VK_SLASH if e.isControlDown || e.isMetaDown => Some(KeyStrokeInfo(InputKey.Character, Some('/'), m))
          case code if isAltShiftChord(e) && code >= VK_A && code <= VK_Z =>
            Some(KeyStrokeInfo(InputKey.Character, Some(code.toChar.toLower), m))
          case code if e.isControlDown || e.isMetaDown =>
            // Modified letters/digits are represented as character strokes for hotkey matching.
            val ch = code.toChar.toLower
            if (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9') then
              Some(KeyStrokeInfo(InputKey.Character, Some(ch), m))
            else None
          case _ => None

  private def isModifierKey(e: KeyEvent): Boolean =
    import KeyEvent.*
    e.getKeyCode match
      case VK_CONTROL | VK_ALT | VK_SHIFT | VK_META => true
      case _                                        => false

  private def modifierOf(e: KeyEvent): Option[(InputKey, Modifier)] =
    import KeyEvent.*
    e.getKeyCode match
      case VK_CONTROL => Some((InputKey.Ctrl, Modifier.Ctrl))
      case VK_ALT     => Some((InputKey.Alt, Modifier.Alt))
      case VK_SHIFT   => Some((InputKey.Shift, Modifier.Shift))
      case VK_META    => Some((InputKey.Meta, Modifier.Meta))
      case _          => None

  private def translateModifierPressed(e: KeyEvent): Option[KeyStrokeInfo] =
    modifierOf(e).flatMap { (inputKey, modifier) =>
      ModifierTapDetector.modifierPressed(pendingModifierTap.get, modifier, e.getWhen) match
        case ModifierTapDetector.Outcome.Emit(state) =>
          pendingModifierTap.set(state)
          Some(KeyStrokeInfo(inputKey, None, Set.empty))
        case ModifierTapDetector.Outcome.Pending(state) =>
          pendingModifierTap.set(state)
          None
    }

  private def translateModifierReleased(e: KeyEvent): Unit =
    modifierOf(e).foreach { (_, modifier) =>
      pendingModifierTap.set(ModifierTapDetector.modifierReleased(pendingModifierTap.get, modifier, e.getWhen))
    }
