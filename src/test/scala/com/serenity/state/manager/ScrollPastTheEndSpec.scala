package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.{Command, CommandCategory, CommandIntent, SettingsIntent, TextDisplayIntent}
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{Event, MoveToEndOfFile, ResizeEvent, ScrollDown, ScrollUp}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.{LayoutEngine, PaneTextLayout, TextRowMetrics, ViewportSize}
import com.serenity.{TestTemp, setBufferForPane}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** The wheel where the view rests past the document's last screen, as typewriter scrolling leaves it, and in a pane a
  * setting has just made shorter (#3278).
  */
class ScrollPastTheEndSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]

  private val paneSize = ViewportSize(90, 40)

  private val code = Vector.tabulate(200)(line => s"val value$line = compute($line)").mkString("\n")
  private val prose =
    Vector.tabulate(60)(line => s"Paragraph $line " + "and so the story goes on " * (1 + line % 7)).mkString("\n")

  final private class Editor(text: String, language: Option[LanguageId]):

    private val (stateManager, id) = (for
      stateManager <- acquire(
        StateManager(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("scroll-past-the-end")),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      _ <- stateManager.updateState(state => state.copy(persisted = state.persisted.copy(config = AppConfig.default)))
      bufferId <- stateManager.createBuffer(text, None)
      _        <- stateManager.updateState(inLanguage(bufferId))
      state    <- stateManager.getCurrentState
      _        <- stateManager.setBufferForPane(state.persisted.layout.editorPanes.keys.head, bufferId)
      _        <- stateManager.applyEvent(ResizeEvent(paneSize))
    yield (stateManager, bufferId)).unsafeRunSync()

    private def inLanguage(bufferId: BufferId)(state: AppState): AppState =
      state.copy(persisted =
        state.persisted.copy(buffers =
          state.persisted.buffers.updatedWith(bufferId)(
            _.map(buffer => buffer.copy(document = buffer.document.copy(language = language)))
          )
        )
      )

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

    /** The rows of the document above the pane's top. */
    def rowsAbove: Int =
      val viewport = buffer.viewport
      CursorViewport
        .visualRowsFor(buffer, state, TestMeasure.wrapCache())
        .rowsBetween(0, viewport.topLine) + viewport.topVisualLine

    /** How far the document's last row, as painted, reaches past the pane's bottom; `None` when it is not painted. */
    def lastRowOverhangPx: Option[Int] =
      val shown      = state
      val layout     = LayoutEngine.calculateLayoutWithUI(shown, paneSize)
      val rect       = LayoutEngine.calculateEditorPaneLayouts(shown, layout).values.head.contentRect
      val fontConfig = shown.persisted.config.editorConfig.fontConfig
      val text = PaneTextLayout.build(
        shown,
        buffer,
        rect,
        FontLoader.previewSpecForRole(fontConfig, TypographyRole.Code),
        FontLoader.previewSpecForRole(fontConfig, TypographyRole.Prose),
        None,
        TestMeasure.wrapCache()
      )
      val snapshot = text.snapshot
      val metrics  = TextRowMetrics.forSnapshot(rect, text.gridMetrics, snapshot, snapshot.usesMeasuredLayout)
      val lastLine = buffer.document.content.lineCount - 1
      val last     = snapshot.visualLines.lastIndexWhere(_.bufferLine == lastLine)
      Option.when(last >= 0)(metrics.lineTopPx(last) + metrics.rowHeightPx(last) - metrics.contentBottomPx)

  private def pastTheEnd(text: String, language: Option[LanguageId]): Editor =
    val editor = Editor(text, language)
    editor.set(TextDisplayIntent.SetTextAreaTopInset(0.10))
    editor.set(TextDisplayIntent.SetTextAreaBottomInset(0.10))
    editor.set(TextDisplayIntent.SetTypewriterScrolling(true))
    editor.send(MoveToEndOfFile)
    editor

  for (name, text, language) <- List(("a code file", code, Some(LanguageId.Scala)), ("prose", prose, None)) do
    s"The wheel past the end of $name" should "move the view up by its step, with typewriter scrolling just turned off" in {
      val editor = pastTheEnd(text, language)
      editor.set(TextDisplayIntent.SetTypewriterScrolling(false))
      val before = editor.rowsAbove

      editor.send(ScrollUp(3))
      editor.rowsAbove shouldBe before - 3
      editor.lastRowOverhangPx.getOrElse(fail("the last row is not painted")) should be <= 0
    }

    it should "move the view up by its step while typewriter scrolling is on" in {
      val editor = pastTheEnd(text, language)
      val before = editor.rowsAbove

      editor.send(ScrollUp(3))
      editor.rowsAbove shouldBe before - 3
    }

    it should "leave the view where it is when turned down" in {
      val editor = pastTheEnd(text, language)
      editor.set(TextDisplayIntent.SetTypewriterScrolling(false))
      val before = editor.rowsAbove

      editor.send(ScrollDown(3))
      editor.rowsAbove shouldBe before
    }

    s"Margins set around $name" should "leave the wheel resting where the last row is whole" in {
      val editor = Editor(text, language)
      editor.set(TextDisplayIntent.SetTextAreaTopInset(0.10))
      editor.set(TextDisplayIntent.SetTextAreaBottomInset(0.10))

      editor.send(ScrollDown(1000))
      editor.lastRowOverhangPx.getOrElse(fail("the last row is not painted")) should be <= 0
    }

    it should "keep a caret at the end of the document in the pane" in {
      val editor = Editor(text, language)
      editor.send(MoveToEndOfFile)
      editor.set(TextDisplayIntent.SetTextAreaTopInset(0.10))
      editor.set(TextDisplayIntent.SetTextAreaBottomInset(0.10))

      editor.lastRowOverhangPx.getOrElse(fail("the last row is not painted")) should be <= 0
    }

    it should "leave a view the wheel had scrolled away where it was" in {
      val editor = Editor(text, language)
      editor.send(ScrollDown(9))
      val before = editor.rowsAbove
      editor.set(TextDisplayIntent.SetTextAreaTopInset(0.10))

      editor.rowsAbove shouldBe before
    }
