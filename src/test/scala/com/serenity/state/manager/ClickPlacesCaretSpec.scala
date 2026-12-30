package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.{Command, CommandCategory, CommandIntent, SettingsIntent, TextDisplayIntent}
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, TextGeometry, ViewportSize}
import com.serenity.{TestTemp, setBufferForPane}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** Where a click puts the caret (#3297). */
class ClickPlacesCaretSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]

  private val paneSize = ViewportSize(90, 40)
  private val code     = Vector.tabulate(200)(line => s"val value$line = compute($line)").mkString("\n")
  private val prose =
    Vector.tabulate(60)(line => s"Paragraph $line " + "and so the story goes on " * (1 + line % 7)).mkString("\n")

  private val markdown =
    Vector
      .tabulate(60)(line => if line % 5 == 0 then s"## Heading $line" else s"Text *slanted* `code` $line " * 4)
      .mkString("\n")

  final private class Editor(text: String, language: Option[LanguageId]):

    private val (stateManager, id) = (for
      stateManager <- acquire(
        StateManager(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("click-places-caret")),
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
      state <- stateManager.getCurrentState
      _     <- stateManager.setBufferForPane(state.persisted.layout.editorPanes.keys.head, bufferId)
      _     <- stateManager.applyEvent(ResizeEvent(paneSize))
    yield (stateManager, bufferId)).unsafeRunSync()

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
    private def scene          = AuthoritativeUiScene(TestMeasure.wrapCache()).forState(state, paneSize)
    def metrics: CellMetrics   = MouseHitTestGeometry.sceneCellMetrics(state)

    /** A pixel of the pane's text, `share` of the way down it. */
    def point(share: Double): (Int, Int) =
      val rect = scene.paneLayouts.get(paneId).map(_.contentRect).getOrElse(fail("no pane"))
      (metrics.toPixelX(rect.x) + 63, metrics.toPixelY(rect.y) + (rect.height * metrics.lineHeight * share).toInt)

    def characterUnder(at: (Int, Int)): CursorPosition =
      TextGeometry
        .positionAt(scene, paneId, at._1, at._2, metrics, measuresText = true)
        .getOrElse(fail(s"nothing painted at $at"))

    def caret: CursorPosition        = buffer.editing.cursors.head.position
    def view: (Int, Int)             = (buffer.viewport.topLine, buffer.viewport.topVisualLine)
    def selection: Option[Selection] = buffer.primarySelection

    def press(at: (Int, Int), count: Int): Unit =
      send(MousePress(metrics.toCol(at._1), metrics.toRow(at._2), Some(at._1), Some(at._2), clickCount = count))

    def click(at: (Int, Int), count: Int = 1): Unit =
      press(at, count)
      send(MouseClick(metrics.toCol(at._1), metrics.toRow(at._2), Some(at._1), Some(at._2), count))

    def wordAt(position: CursorPosition): Selection =
      EditorMouseTargeting
        .wordSelectionAtCursor(buffer, position, EditingContext.wordStyle(state, buffer))
        .getOrElse(fail(s"no word at $position"))

  private def editor(text: String, language: Option[LanguageId], margins: Boolean, typewriter: Boolean): Editor =
    val editor = Editor(text, language)
    if margins then
      editor.set(TextDisplayIntent.SetTextAreaTopInset(0.10))
      editor.set(TextDisplayIntent.SetTextAreaBottomInset(0.10))
    editor.set(TextDisplayIntent.SetTypewriterScrolling(typewriter))
    editor

  private val documents =
    List(
      ("code", code, Some(LanguageId.Scala)),
      ("prose", prose, None),
      ("Markdown", markdown, Some(LanguageId.Markdown))
    )

  for
    (name, text, language) <- documents
    margins                <- List(false, true)
    typewriter             <- List(false, true)
  do
    val setUp =
      s"${if margins then "with" else "without"} margins and typewriter scrolling ${if typewriter then "on" else "off"}"
    s"A click in $name $setUp" should "put the caret at the character under the pointer, wherever the view is" in {
      val shown = editor(text, language, margins, typewriter)
      for
        move  <- List(None, Some(ScrollDown(9)), Some(MoveToEndOfFile))
        share <- List(0.1, 0.5, 0.9)
      do
        move.foreach(shown.send)
        val at       = shown.point(share)
        val expected = shown.characterUnder(at)
        shown.click(at)
        withClue(s"$move, $share down the pane: ")(shown.caret shouldBe expected)
    }

  for (name, text, language) <- documents do
    s"A double click in $name with typewriter scrolling on" should "select the word the first click landed on, though that click moved the text" in {
      val shown   = editor(text, language, margins = false, typewriter = true)
      val at      = shown.point(0.9)
      val clicked = shown.characterUnder(at)
      val before  = shown.view

      shown.click(at)
      shown.view should not be before
      shown.press(at, count = 2)
      shown.caret shouldBe clicked
      shown.click(at, count = 2)
      shown.selection shouldBe Some(shown.wordAt(clicked))
    }

  "A triple click with typewriter scrolling on" should "select the line the first click landed on" in {
    val shown   = editor(code, Some(LanguageId.Scala), margins = false, typewriter = true)
    val at      = shown.point(0.9)
    val clicked = shown.characterUnder(at)
    (1 to 3).foreach(shown.click(at, _))
    shown.selection.map(selection => (selection.anchor.line, selection.focus.line)) shouldBe
      Some((clicked.line, clicked.line))
  }

  "A double click after the text it began on is gone" should "select the word under the pointer" in {
    val shown = editor("first line\nlast words", None, margins = false, typewriter = false)
    val at    = shown.point(0.9)
    shown.click(at)
    List(SelectAll, DeleteBackward, InsertChar('w')).foreach(shown.send)
    shown.click(at, count = 2)
    shown.selection shouldBe Some(shown.wordAt(CursorPosition(0, 1)))
  }
