package com.serenity

import java.awt.event.{InputEvent, KeyEvent}
import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicInteger
import javax.swing.JPanel

import scala.concurrent.ExecutionContext
import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.unsafe.{IORuntime, IORuntimeConfig}
import cats.effect.{Deferred, IO}
import cats.syntax.parallel.*
import com.serenity.input.{InputRouter, PendingInput}
import com.serenity.keystroke.events.{
  Event,
  InsertChar,
  MouseButton,
  MouseClick,
  MouseDrag,
  MouseMove,
  MousePress,
  MouseRenderMetrics,
  MouseWheel,
  ScrollLeft,
  ScrollRight
}
import com.serenity.keystroke.translators.{TextEntryTranslator, Translator}
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.terminal.SwingInputHandler
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SwingInputHandlerSpec extends AnyFlatSpec with Matchers:

  private val StreamObservationTimeout = 10.seconds
  private val IdleBeforeInput          = 100.millis

  "SwingInputHandler" should "terminate its event stream when shutdown is requested while idle" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))

    val program = for
      awaiting <- Deferred[IO, Unit]
      _ <- (
        awaiting.complete(()) >> handler.eventStream.compile.drain,
        awaiting.get >> handler.shutdown
      ).parMapN((_, _) => ())
    yield ()

    program.unsafeRunTimed(StreamObservationTimeout).shouldBe(defined)
  }

  it should "terminate event streams that subscribe after shutdown has already completed" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))

    val program = handler.shutdown >> handler.eventStream.compile.drain

    program.unsafeRunTimed(StreamObservationTimeout).shouldBe(defined)
  }

  it should "hold no thread while it waits for input, and still see the input as it comes" in {
    val handler         = typingHandler()
    val blockingTasks   = new AtomicInteger(0)
    val (runtime, stop) = runtimeCounting(blockingTasks)

    val program = for
      stream <- handler.inputBatches.take(1).compile.toList.start
      _      <- IO.sleep(IdleBeforeInput) >> IO(handler.submitTypedChar('a'))
      taken  <- stream.joinWithNever
    yield taken.map(_.size)

    val taken =
      try program.unsafeRunTimed(StreamObservationTimeout)(using runtime)
      finally stop()

    taken shouldBe Some(List(1))
    blockingTasks.get shouldBe 0
  }

  it should "stop at once when its stream is cancelled while idle, and give a later stream the input after it" in {
    val handler = typingHandler()

    val program = for
      stream    <- handler.eventStream.compile.drain.start
      _         <- IO.sleep(IdleBeforeInput)
      cancelled <- stream.cancel.as(true).timeoutTo(StreamObservationTimeout, IO.pure(false))
      _         <- IO(handler.submitTypedChar('a'))
      later     <- handler.eventStream.take(1).compile.toList
    yield (cancelled, later)

    program.unsafeRunTimed(StreamObservationTimeout * 3) shouldBe Some((true, List(InsertChar('a'))))
  }

  it should "miss no key typed at the moment it starts waiting" in {
    val handler = typingHandler()
    val typed   = 20_000

    // One key at a time, each typed as soon as the last is taken, so that most land while the reader is going to wait.
    val program = handler.inputBatches
      .map(_.size)
      .evalTap(taken => IO.executionContext.flatMap(ec => IO(ec.execute(() => typeKeys(handler, taken)))))
      .scan(0)(_ + _)
      .find(_ >= typed)
      .compile
      .last

    typeKeys(handler, 1)
    program.unsafeRunTimed(StreamObservationTimeout * 3).flatten shouldBe Some(typed)
  }

  it should "preserve callback order across keyboard and mouse input" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val key       = component.getKeyListeners.head
    val mouse     = component.getMouseListeners.head
    val motion    = component.getMouseMotionListeners.head

    key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, 1L, 0, KeyEvent.VK_UNDEFINED, 'a'))
    motion.mouseMoved(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_MOVED, 2L, 0, 8, 16, 0, false)
    )
    key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, 3L, 0, KeyEvent.VK_UNDEFINED, 'b'))
    mouse.mouseClicked(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_CLICKED, 4L, 0, 16, 32, 1, false)
    )

    handler.eventStream.take(4).compile.toList.unsafeRunSync() shouldBe List(
      InsertChar('a'),
      MouseMove(1, 1, Some(8), Some(16), shiftDown = false),
      InsertChar('b'),
      MouseClick(
        2,
        2,
        Some(16),
        Some(32),
        clickCount = 1,
        shiftDown = false,
        button = MouseButton.Other,
        renderMetrics = Some(MouseRenderMetrics(CellMetrics(8, 16, 13), CellMetrics(8, 16, 13)))
      )
    )
  }

  it should "hand over everything queued as one batch, in order, with keystrokes left untranslated" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val key       = component.getKeyListeners.head
    val motion    = component.getMouseMotionListeners.head

    key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, 1L, 0, KeyEvent.VK_UNDEFINED, 'a'))
    motion.mouseMoved(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_MOVED, 2L, 0, 8, 16, 0, false)
    )
    key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, 3L, 0, KeyEvent.VK_UNDEFINED, 'b'))

    handler.inputBatches.take(1).compile.toList.unsafeRunTimed(StreamObservationTimeout).map(_.map(_.toList)) shouldBe
      Some(
        List(
          List(
            PendingInput.Keystroke(KeyStrokeInfo(InputKey.Character, Some('a'), Set.empty)),
            PendingInput.Ready(MouseMove(1, 1, Some(8), Some(16), shiftDown = false)),
            PendingInput.Keystroke(KeyStrokeInfo(InputKey.Character, Some('b'), Set.empty))
          )
        )
      )
  }

  it should "end its input batches when shutdown is requested while they wait for input" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))

    val program = for
      awaiting <- Deferred[IO, Unit]
      _ <- (
        awaiting.complete(()) >> handler.inputBatches.compile.drain,
        awaiting.get >> handler.shutdown
      ).parMapN((_, _) => ())
    yield ()

    program.unsafeRunTimed(StreamObservationTimeout).shouldBe(defined)
  }

  it should "coalesce only superseded adjacent mouse moves and drags" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val key       = component.getKeyListeners.head
    val mouse     = component.getMouseListeners.head
    val motion    = component.getMouseMotionListeners.head

    motion.mouseMoved(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_MOVED, 1L, 0, 8, 16, 0, false)
    )
    motion.mouseMoved(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_MOVED, 2L, 0, 16, 32, 0, false)
    )
    mouse.mousePressed(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_PRESSED, 3L, 0, 24, 48, 1, false)
    )
    key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, 4L, 0, KeyEvent.VK_UNDEFINED, 'x'))
    motion.mouseDragged(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_DRAGGED, 5L, 0, 32, 64, 0, false)
    )
    motion.mouseDragged(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_DRAGGED, 6L, 0, 40, 80, 0, false)
    )

    handler.eventStream.take(4).compile.toList.unsafeRunSync() shouldBe List(
      MouseMove(2, 2, Some(16), Some(32), shiftDown = false),
      MousePress(3, 3, Some(24), Some(48), shiftDown = false, button = MouseButton.Other),
      InsertChar('x'),
      MouseDrag(5, 5, Some(40), Some(80), shiftDown = false, button = MouseButton.Other)
    )
  }

  it should "convert pixel coordinates to cell coordinates and propagate shift-down for every mouse handler" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val mouse     = component.getMouseListeners.head
    val motion    = component.getMouseMotionListeners.head

    mouse.mousePressed(
      java.awt.event.MouseEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_PRESSED,
        1L,
        InputEvent.SHIFT_DOWN_MASK,
        24,
        48,
        1,
        false
      )
    )
    mouse.mouseClicked(
      java.awt.event.MouseEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_CLICKED,
        2L,
        InputEvent.SHIFT_DOWN_MASK,
        32,
        64,
        1,
        false
      )
    )
    motion.mouseMoved(
      java.awt.event
        .MouseEvent(component, java.awt.event.MouseEvent.MOUSE_MOVED, 3L, InputEvent.SHIFT_DOWN_MASK, 40, 80, 0, false)
    )
    motion.mouseDragged(
      java.awt.event.MouseEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_DRAGGED,
        4L,
        InputEvent.SHIFT_DOWN_MASK,
        48,
        96,
        0,
        false
      )
    )

    handler.eventStream.take(4).compile.toList.unsafeRunSync() shouldBe List(
      MousePress(3, 3, Some(24), Some(48), shiftDown = true, button = MouseButton.Other),
      MouseClick(
        4,
        4,
        Some(32),
        Some(64),
        clickCount = 1,
        shiftDown = true,
        button = MouseButton.Other,
        renderMetrics = Some(MouseRenderMetrics(CellMetrics(8, 16, 13), CellMetrics(8, 16, 13)))
      ),
      MouseMove(5, 5, Some(40), Some(80), shiftDown = true),
      MouseDrag(6, 6, Some(48), Some(96), shiftDown = true, button = MouseButton.Other)
    )
  }

  it should "enqueue callbacks without waiting for event processing" in {
    val component = new JPanel()
    val program = for
      consumerStarted <- Deferred[IO, Unit]
      releaseConsumer <- Deferred[IO, Unit]
      callbackDone    <- Deferred[IO, Unit]
      router = new InputRouter[IO, Event]:
        override def eventStream(infoStream: fs2.Stream[IO, KeyStrokeInfo]): fs2.Stream[IO, Event] =
          infoStream.evalMap(_ => consumerStarted.complete(()) >> releaseConsumer.get.as(InsertChar('a')))
        override def setActiveTranslator(translator: Translator[Event]): IO[Unit] = IO.unit
        override def getActiveTranslator: IO[Translator[Event]]                   = IO.pure(new TextEntryTranslator)
      handler = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
      key     = component.getKeyListeners.head
      motion  = component.getMouseMotionListeners.head
      eventFiber <- handler.eventStream.compile.drain.start
      _ = key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, 1L, 0, KeyEvent.VK_UNDEFINED, 'a'))
      _ <- consumerStarted.get
      _ <- IO.blocking(
        motion.mouseMoved(
          java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_MOVED, 2L, 0, 8, 16, 0, false)
        )
      ) >> callbackDone.complete(())
      callbackObserved <- callbackDone.get.as(true).timeoutTo(1.second, IO.pure(false))
      _                <- releaseConsumer.complete(())
      _                <- handler.shutdown
      _                <- eventFiber.joinWithNever
    yield callbackObserved

    program.unsafeRunSync() shouldBe true
  }

  it should "emit macOS printable typed characters without command modifiers" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val event = KeyEvent(
      component,
      KeyEvent.KEY_TYPED,
      System.currentTimeMillis(),
      InputEvent.SHIFT_DOWN_MASK,
      KeyEvent.VK_UNDEFINED,
      '£'
    )

    component.getKeyListeners.head.keyTyped(event)

    handler.keyStrokeInfoStream.take(1).compile.last.unsafeRunTimed(StreamObservationTimeout).flatten shouldBe
      Some(KeyStrokeInfo(InputKey.Character, Some('£'), Set.empty))
  }

  it should "emit command-modified pressed letters as meta character strokes" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val event = KeyEvent(
      component,
      KeyEvent.KEY_PRESSED,
      System.currentTimeMillis(),
      InputEvent.META_DOWN_MASK,
      KeyEvent.VK_P,
      'P'
    )

    component.getKeyListeners.head.keyPressed(event)

    handler.keyStrokeInfoStream.take(1).compile.last.unsafeRunTimed(StreamObservationTimeout).flatten shouldBe
      Some(KeyStrokeInfo(InputKey.Character, Some('p'), Set(Modifier.Meta)))
  }

  it should "emit a double-tap stroke only after the modifier is released" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val listener  = component.getKeyListeners.head
    val now       = System.currentTimeMillis()

    listener.keyPressed(KeyEvent(component, KeyEvent.KEY_PRESSED, now, 0, KeyEvent.VK_CONTROL, '\u0000'))
    listener.keyReleased(KeyEvent(component, KeyEvent.KEY_RELEASED, now, 0, KeyEvent.VK_CONTROL, '\u0000'))
    listener.keyPressed(
      KeyEvent(component, KeyEvent.KEY_PRESSED, now + 200, InputEvent.CTRL_DOWN_MASK, KeyEvent.VK_CONTROL, '\u0000')
    )

    handler.keyStrokeInfoStream.take(1).compile.last.unsafeRunTimed(StreamObservationTimeout).flatten shouldBe
      Some(KeyStrokeInfo(InputKey.Ctrl, None, Set.empty))
  }

  it should "ignore held-modifier auto-repeat presses" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val listener  = component.getKeyListeners.head
    val now       = System.currentTimeMillis()

    listener.keyPressed(KeyEvent(component, KeyEvent.KEY_PRESSED, now, 0, KeyEvent.VK_CONTROL, '\u0000'))
    listener.keyPressed(
      KeyEvent(component, KeyEvent.KEY_PRESSED, now + 100, InputEvent.CTRL_DOWN_MASK, KeyEvent.VK_CONTROL, '\u0000')
    )

    handler.keyStrokeInfoStream.take(1).compile.last.unsafeRunTimed(250.millis) shouldBe None
  }

  it should "ignore modifier taps outside the 200 millisecond double-tap window" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val listener  = component.getKeyListeners.head
    val now       = System.currentTimeMillis()

    listener.keyPressed(KeyEvent(component, KeyEvent.KEY_PRESSED, now, 0, KeyEvent.VK_CONTROL, '\u0000'))
    listener.keyReleased(KeyEvent(component, KeyEvent.KEY_RELEASED, now, 0, KeyEvent.VK_CONTROL, '\u0000'))
    listener.keyPressed(
      KeyEvent(component, KeyEvent.KEY_PRESSED, now + 201, InputEvent.CTRL_DOWN_MASK, KeyEvent.VK_CONTROL, '\u0000')
    )

    handler.keyStrokeInfoStream.take(1).compile.last.unsafeRunTimed(250.millis) shouldBe None
  }

  // Horizontal scroll-gesture support (issue #1568): a plain wheel notch still scrolls vertically; shift-held is the
  // documented convention (also used by e.g. VS Code and other editors, given AWT's `MouseWheelEvent` exposes no
  // separate horizontal-delta channel of its own) this handler now uses to tell a horizontal gesture apart from a
  // vertical one.
  it should "convert a plain mouse wheel notch into vertical scroll events" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val wheel     = component.getMouseWheelListeners.head

    wheel.mouseWheelMoved(
      new java.awt.event.MouseWheelEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_WHEEL,
        1L,
        0,
        0,
        0,
        0,
        false,
        java.awt.event.MouseWheelEvent.WHEEL_UNIT_SCROLL,
        1,
        1
      )
    )
    wheel.mouseWheelMoved(
      new java.awt.event.MouseWheelEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_WHEEL,
        2L,
        0,
        0,
        0,
        0,
        false,
        java.awt.event.MouseWheelEvent.WHEEL_UNIT_SCROLL,
        1,
        -1
      )
    )

    handler.eventStream.take(2).compile.toList.unsafeRunTimed(StreamObservationTimeout) shouldBe Some(
      List(MouseWheel(0, 0, 3, Some(0), Some(0)), MouseWheel(0, 0, -3, Some(0), Some(0)))
    )
  }

  it should "convert a shift-held mouse wheel notch into horizontal scroll events instead of vertical ones" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val wheel     = component.getMouseWheelListeners.head

    wheel.mouseWheelMoved(
      new java.awt.event.MouseWheelEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_WHEEL,
        1L,
        InputEvent.SHIFT_DOWN_MASK,
        0,
        0,
        0,
        false,
        java.awt.event.MouseWheelEvent.WHEEL_UNIT_SCROLL,
        1,
        1
      )
    )
    wheel.mouseWheelMoved(
      new java.awt.event.MouseWheelEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_WHEEL,
        2L,
        InputEvent.SHIFT_DOWN_MASK,
        0,
        0,
        0,
        false,
        java.awt.event.MouseWheelEvent.WHEEL_UNIT_SCROLL,
        1,
        -1
      )
    )

    handler.eventStream.take(2).compile.toList.unsafeRunTimed(StreamObservationTimeout) shouldBe Some(
      List(ScrollRight(3), ScrollLeft(3))
    )
  }

  it should "ignore a wheel event with no rotation" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val handler   = new SwingInputHandler[IO, Event](component, router, () => CellMetrics(8, 16, 13))
    val wheel     = component.getMouseWheelListeners.head

    wheel.mouseWheelMoved(
      new java.awt.event.MouseWheelEvent(
        component,
        java.awt.event.MouseEvent.MOUSE_WHEEL,
        1L,
        0,
        0,
        0,
        0,
        false,
        java.awt.event.MouseWheelEvent.WHEEL_UNIT_SCROLL,
        1,
        0
      )
    )
    val key = component.getKeyListeners.head
    key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, 2L, 0, KeyEvent.VK_UNDEFINED, 'a'))

    handler.eventStream.take(1).compile.last.unsafeRunTimed(StreamObservationTimeout).flatten shouldBe
      Some(InsertChar('a'))
  }

  private def typeTwoKeysAroundAMouseMove(component: JPanel): Unit =
    val key    = component.getKeyListeners.head
    val motion = component.getMouseMotionListeners.head
    key.keyTyped(KeyEvent(component, KeyEvent.KEY_TYPED, System.currentTimeMillis(), 0, KeyEvent.VK_UNDEFINED, 'a'))
    motion.mouseMoved(
      java.awt.event.MouseEvent(component, java.awt.event.MouseEvent.MOUSE_MOVED, 2L, 0, 8, 16, 0, false)
    )
    key.keyPressed(
      KeyEvent(
        component,
        KeyEvent.KEY_PRESSED,
        System.currentTimeMillis(),
        0,
        KeyEvent.VK_LEFT,
        KeyEvent.CHAR_UNDEFINED
      )
    )

  it should "stamp each keystroke, and only keystrokes, onto the latency trace as it is queued and taken" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val timings   = com.serenity.diagnostics.FrameTimings()
    timings.keyLatency.setEnabled(true)
    val handler = new SwingInputHandler[IO, Event](
      component,
      router,
      () => CellMetrics(8, 16, 13),
      () => CellMetrics(8, 16, 13),
      frameTimings = timings
    )

    typeTwoKeysAroundAMouseMove(component)
    val batches = handler.inputBatches.take(1).compile.toList.unsafeRunTimed(StreamObservationTimeout)

    batches.map(_.map(_.size)) shouldBe Some(List(3))
    timings.keyLatency.pendingKeys.map(key => (key.seq, key.enqueuedAt.isDefined, key.dequeuedAt.isDefined)) shouldBe
      Vector((0L, true, true), (1L, true, true))
  }

  it should "leave the latency trace empty while it is off" in {
    val component = new JPanel()
    val router    = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val timings   = com.serenity.diagnostics.FrameTimings()
    val handler = new SwingInputHandler[IO, Event](
      component,
      router,
      () => CellMetrics(8, 16, 13),
      () => CellMetrics(8, 16, 13),
      frameTimings = timings
    )

    typeTwoKeysAroundAMouseMove(component)
    val batches = handler.inputBatches.take(1).compile.toList.unsafeRunTimed(StreamObservationTimeout)

    batches.map(_.map(_.size)) shouldBe Some(List(3))
    timings.keyLatency.pendingKeys shouldBe empty
  }

  private def typeKeys(handler: SwingInputHandler[IO, Event], count: Int): Unit =
    (1 to count).foreach(_ => handler.submitTypedChar('a'))

  private def typingHandler(): SwingInputHandler[IO, Event] =
    val router = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    new SwingInputHandler[IO, Event](new JPanel(), router, () => CellMetrics(8, 16, 13))

  /** A runtime of plain executors: the default one runs blocking work on its own compute threads, where it cannot be
    * counted.
    */
  private def runtimeCounting(blockingTasks: AtomicInteger): (IORuntime, () => Unit) =
    val compute                    = Executors.newFixedThreadPool(2)
    val blocking                   = Executors.newCachedThreadPool()
    val (scheduler, stopScheduler) = IORuntime.createDefaultScheduler("swing-input-scheduler")
    val counted = ExecutionContext.fromExecutor { task =>
      val _ = blockingTasks.incrementAndGet()
      blocking.execute(task)
    }
    val stop = () =>
      val _ = compute.shutdownNow()
      val _ = blocking.shutdownNow()
      stopScheduler()
    (IORuntime(ExecutionContext.fromExecutor(compute), counted, scheduler, () => (), IORuntimeConfig()), stop)
