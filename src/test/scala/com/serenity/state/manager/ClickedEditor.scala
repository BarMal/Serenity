package com.serenity.state.manager

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref, Resource}
import com.serenity.command.{Command, CommandCategory, CommandIntent, SettingsIntent, TextDisplayIntent}
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.models.*
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, TextGeometry, ViewportSize}
import com.serenity.{TestTemp, setBufferForPane}
import org.scalatest.Assertions.fail
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** One document open in one pane, to click in and to ask where the text is (#3297). */
final private[manager] class ClickedEditor private (
    stateManager: StateManager,
    id: BufferId,
    size: ViewportSize,
    screen: Ref[IO, Option[AppState]]
):

  def state: AppState          = stateManager.getCurrentState.unsafeRunSync()
  def buffer: Buffer           = state.persisted.buffers(id)
  def send(event: Event): Unit = stateManager.applyEvent(event).unsafeRunSync()

  def set(intent: TextDisplayIntent): Unit =
    stateManager
      .executeCommand(
        Command
          .typed("test", "", CommandIntent.Settings(SettingsIntent.TextDisplay(intent)), CommandCategory.Settings)
      )
      .unsafeRunSync()

  private def paneId: PaneId = state.persisted.layout.editorPanes.keys.head
  private def scene          = AuthoritativeUiScene(TestMeasure.wrapCache()).forState(state, size)
  def metrics: CellMetrics   = MouseHitTestGeometry.sceneCellMetrics(state)

  /** A pixel of the pane's text, `share` of the way down it. */
  def point(share: Double): (Int, Int) =
    val rect = scene.paneLayouts.get(paneId).map(_.contentRect).getOrElse(fail("no pane"))
    (metrics.toPixelX(rect.x) + 63, metrics.toPixelY(rect.y) + (rect.height * metrics.lineHeight * share).toInt)

  def characterUnder(at: (Int, Int)): CursorPosition =
    TextGeometry
      .positionAt(scene, paneId, at._1, at._2, metrics, measuresText = true)
      .getOrElse(fail(s"nothing painted at $at"))

  /** A pixel just inside the character at `position`. */
  def pointOf(position: CursorPosition): (Int, Int) =
    val painted = scene
    val cells   = metrics
    val rect    = painted.paneLayouts.get(paneId).map(_.contentRect).getOrElse(fail("no pane"))
    val points =
      for
        y <- Iterator.range(cells.toPixelY(rect.y) + 2, cells.toPixelY(rect.y + rect.height), 4)
        x <- Iterator.range(cells.toPixelX(rect.x), cells.toPixelX(rect.x + rect.width))
        if TextGeometry.positionAt(painted, paneId, x, y, cells, measuresText = true).contains(position)
      yield (x, y)
    points.nextOption().getOrElse(fail(s"$position is not shown"))

  def lineAt(position: CursorPosition): Selection =
    EditorMouseTargeting.lineSelectionAtCursor(buffer, position).getOrElse(fail(s"no line at $position"))

  def caret: CursorPosition        = buffer.editing.cursors.head.position
  def view: (Int, Int)             = (buffer.viewport.topLine, buffer.viewport.topVisualLine)
  def selection: Option[Selection] = buffer.primarySelection

  def press(at: (Int, Int), count: Int): Unit =
    send(MousePress(metrics.toCol(at._1), metrics.toRow(at._2), Some(at._1), Some(at._2), clickCount = count))

  /** A frame drawn from the state as it is now is on screen. */
  def showFrame(): Unit = screen.set(Some(state)).unsafeRunSync()

  def click(at: (Int, Int), count: Int = 1): Unit =
    press(at, count)
    release(at, count)

  def drag(to: (Int, Int)): Unit =
    send(MouseDrag(metrics.toCol(to._1), metrics.toRow(to._2), Some(to._1), Some(to._2)))

  def release(at: (Int, Int), count: Int = 1): Unit =
    send(MouseClick(metrics.toCol(at._1), metrics.toRow(at._2), Some(at._1), Some(at._2), count))

  def wordAt(position: CursorPosition): Selection =
    EditorMouseTargeting
      .wordSelectionAtCursor(buffer, position, EditingContext.wordStyle(state, buffer))
      .getOrElse(fail(s"no word at $position"))

private[manager] object ClickedEditor:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]

  def open(
    acquire: Resource[IO, StateManager] => IO[StateManager],
    text: String,
    language: Option[LanguageId],
    size: ViewportSize
  ): IO[ClickedEditor] =
    for
      stateManager <- acquire(
        StateManager(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("clicked-editor")),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      _ <- stateManager.updateState(state => state.copy(persisted = state.persisted.copy(config = AppConfig.default)))
      bufferId <- stateManager.createBuffer(text, None)
      _ <- stateManager.updateState(state =>
        state.copy(persisted =
          state.persisted.copy(buffers =
            state.persisted.buffers.updatedWith(bufferId)(
              _.map(buffer => buffer.copy(document = buffer.document.copy(language = language)))
            )
          )
        )
      )
      state  <- stateManager.getCurrentState
      _      <- stateManager.setBufferForPane(state.persisted.layout.editorPanes.keys.head, bufferId)
      _      <- stateManager.applyEvent(ResizeEvent(size))
      screen <- Ref.of[IO, Option[AppState]](None)
      _      <- stateManager.runtimeLifecycle.followScreen(screen.get)
    yield new ClickedEditor(stateManager, bufferId, size, screen)
