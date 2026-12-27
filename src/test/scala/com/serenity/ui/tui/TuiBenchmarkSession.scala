package com.serenity.ui.tui

import java.io.{StringWriter, Writer}

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{Event, ResizeEvent}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.createBuffer
import com.serenity.state.manager.{DamageProducer, RenderCaches, StateManager}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{PerfAllocation, SharedDictionary}
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.{TestTemp, setBufferForPane}
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** The state manager a TUI session runs on and the frame it paints, with no terminal behind them, for the `tui.*`
  * benchmark rows: [[TuiSession]] also decodes input bytes and replays the output, which would be timed with the frame.
  */
final class TuiBenchmarkSession(stateManager: StateManager)(using IORuntime):

  def state: AppState = stateManager.getCurrentState.unsafeRunSync()

  def caches: RenderCaches = stateManager.renderCaches

  def press(event: Event): Unit = stateManager.applyEvent(event).unsafeRunSync()

object TuiBenchmarkSession:

  /** A session with `text` open, word-wrapped, in a terminal of `size`. */
  def holding(text: String, size: ViewportSize)(using IORuntime, Balance): TuiBenchmarkSession =
    given LoggerFactory[IO] = NoOpFactory[IO]
    val config              = TuiEnvironment.DefaultConfig.withWordWrap(true)
    val stateManager =
      (for
        manager <- PerfAllocation.unowned(
          TuiRuntime.makeStateManager(
            config.withHotkeyConfig(config.inputConfig.hotkeyConfig.forTerminalUse),
            sessionRootOverride = Some(TestTemp.directory("serenity-tui-benchmarks")),
            configPersistencePath = None,
            projectTasksEnabled = false,
            dictionaryCache = SharedDictionary.cacheFor(config)
          )(NoOpLogger[IO])
        )
        buffer <- manager.createBuffer(text, None)
        state  <- manager.getCurrentState
        _      <- manager.setBufferForPane(state.persisted.layout.editorPanes.keys.head, buffer)
        _      <- manager.applyEvent(ResizeEvent(size))
        _      <- manager.runtimeLifecycle.awaitEffects
      yield manager).unsafeRunSync()
    TuiBenchmarkSession(stateManager)

/** One terminal, painted frame after frame as `TuiRuntime` paints it, caret included and flushed to `writer`. */
final class TuiPaintedTerminal(size: ViewportSize, caches: RenderCaches, writer: Writer):

  private val surface =
    new TerminalRenderSurface(size.width, size.height, writer, CellMetrics.cellUnit, scrollRegions = true)

  def paint(state: AppState, damage: Damage): Unit =
    TuiRuntime.paintFrame(state, surface, size, cursorVisible = true, cursorColor = None, damage, caches)

/** Paints `after` over `before` and back again, each frame told what its step damaged, as the running session tells it;
  * `damageOf` differs only where a spec shows that wrong damage is caught.
  */
final class TuiFrameTransition(
    before: AppState,
    after: AppState,
    size: ViewportSize,
    caches: RenderCaches,
    damageOf: Balance ?=> (AppState, AppState) => Damage = DamageProducer.forTransition(_, _)
)(using Balance):
  private val forward  = damageOf(before, after)
  private val backward = damageOf(after, before)
  private val steps    = Iterator.continually(List(after -> forward, before -> backward)).flatten
  private val terminal = TuiPaintedTerminal(size, caches, Writer.nullWriter())
  terminal.paint(before, Damage.Everything)

  def nextFrame(): Unit = terminal.paint.tupled(steps.next())

  /** Whether each step changes the terminal and leaves it as painting that state from scratch would; says how not. */
  def problems: List[String] =
    val output = StringWriter()
    val kept   = TuiPaintedTerminal(size, RenderCaches.create(), output)
    kept.paint(before, Damage.Everything)
    val start = TerminalEmulator.blank(size.width, size.height).consume(output.toString)
    val (_, found) =
      List(("forward", after, forward), ("back", before, backward)).foldLeft((start, List.empty[String])) {
        case ((shown, found), (step, state, damage)) =>
          output.getBuffer.setLength(0)
          kept.paint(state, damage)
          val next = shown.consume(output.toString)
          val here =
            Option
              .when(TuiFrameTransition.visible(next) == TuiFrameTransition.visible(shown))(
                s"$step: the frame changed nothing on the terminal"
              )
              .toList ++ TuiFrameTransition
              .differingRows(next, fromScratch(state))
              .map(row => s"$step: row $row is not what painting from scratch shows")
          (next, found ++ here)
      }
    found

  private def fromScratch(state: AppState): TerminalEmulator =
    val output = StringWriter()
    TuiPaintedTerminal(size, RenderCaches.create(), output).paint(state, Damage.Everything)
    TerminalEmulator.blank(size.width, size.height).consume(output.toString)

object TuiFrameTransition:

  /** What a reader sees: a blank cell's text colour shows nowhere, and a partial frame may leave another one there. */
  private def visible(terminal: TerminalEmulator): Vector[Vector[TerminalCell]] =
    terminal.frame.cells.map(_.map(cell => if cell.text.isBlank then cell.copy(fg = cell.bg) else cell))

  private def differingRows(a: TerminalEmulator, b: TerminalEmulator): List[Int] =
    visible(a).zip(visible(b)).zipWithIndex.collect { case ((left, right), row) if left != right => row }.toList
