package com.serenity.perf

import java.nio.file.Path

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{Event, InsertChar, LspEvent, NewLine}
import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{LspPosition, LspRange, LspTextEdit, SemanticToken, SemanticTokenData}
import com.serenity.rope.{Balance, Rope}
import com.serenity.setCursorPosition
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, Buffer, BufferId, Document}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A semantic token stays on its characters in the very state an edit commits, as a squiggle or a find highlight does
  * (#1924), instead of painting its old columns over the new text until a later event moves it.
  */
class SemanticTokensFollowTheirTextSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val text = "val name = 1\nobject Foo\nend"

  private val held = List(token(0, 4, 4, "variable"), token(1, 7, 3, "class"), token(2, 0, 3, "keyword"))

  private def token(line: Int, start: Int, length: Int, tokenType: String): SemanticToken =
    SemanticToken(line, start, length, tokenType, Set.empty)

  private def withTokens(state: AppState, uri: DocumentUri, tokens: List[SemanticToken]): AppState =
    val languageService = state.runtime.languageService
    val held            = languageService.semanticTokensState
    state.copy(runtime =
      state.runtime.copy(languageService =
        languageService.copy(semanticTokensState =
          held.copy(byUri = held.byUri.updated(uri, SemanticTokenData.from(tokens)))
        )
      )
    )

  private def uriOf(state: AppState, bufferId: BufferId): DocumentUri =
    state.runtime.bufferIndexMemos.uriFor(state.persisted.buffers(bufferId))

  private def tokensOf(state: AppState, uri: DocumentUri): List[SemanticToken] =
    state.runtime.languageService.semanticTokensState.byUri.get(uri).fold(Nil)(_.tokens)

  private def manager(): (StateManager, BufferId) =
    LaptopFrameBenchmarks.stateManagerHolding(text)

  /** `events` typed from (`line`, `column`) into [[text]] holding [[held]]; the state they commit, with its URI. */
  private def typed(line: Int, column: Int, events: Event*): (AppState, DocumentUri) =
    val (stateManager, bufferId) = manager()
    stateManager.updateState(state => withTokens(state, uriOf(state, bufferId), held)).unsafeRunSync()
    val paneId = stateManager.getCurrentState
      .unsafeRunSync()
      .persisted
      .layout
      .editorPanes
      .keys
      .headOption
      .getOrElse(fail("no editor pane"))
    stateManager.setCursorPosition(paneId, line, column).unsafeRunSync()
    events.foreach(event => stateManager.applyEvent(event).unsafeRunSync())
    val state = stateManager.getCurrentState.unsafeRunSync()
    (state, uriOf(state, bufferId))

  "A semantic token" should "stay on its characters when a key is typed before it on its line" in {
    val (state, uri) = typed(0, 0, InsertChar('x'))
    tokensOf(state, uri) shouldBe
      List(token(0, 5, 4, "variable"), token(1, 7, 3, "class"), token(2, 0, 3, "keyword"))
  }

  it should "move down with its line when a line is added above it" in {
    val (state, uri) = typed(0, 0, NewLine)
    tokensOf(state, uri) shouldBe
      List(token(1, 4, 4, "variable"), token(2, 7, 3, "class"), token(3, 0, 3, "keyword"))
  }

  it should "grow with a key typed inside it" in {
    val (state, uri) = typed(0, 6, InsertChar('x'))
    tokensOf(state, uri).headOption shouldBe Some(token(0, 4, 5, "variable"))
  }

  it should "be dropped when a line break splits it" in {
    val (state, uri) = typed(1, 8, NewLine)
    tokensOf(state, uri) shouldBe List(token(0, 4, 4, "variable"), token(3, 0, 3, "keyword"))
  }

  "The tokens of a buffer no pane shows" should "move with a workspace edit that changes it" in {
    val hiddenId   = BufferId(41)
    val hiddenPath = Path.of("/tmp/serenity-semantic-carry-spec/Hidden.scala")
    val hidden = Buffer(hiddenId, Document(Rope(text), filePath = Some(hiddenPath), language = Some(LanguageId.Scala)))
    val (stateManager, _) = manager()
    stateManager
      .updateState { state =>
        val placed =
          state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers.updated(hiddenId, hidden)))
        withTokens(placed, uriOf(placed, hiddenId), held)
      }
      .unsafeRunSync()
    val edit = LspTextEdit(LspRange(LspPosition(0, 0), LspPosition(0, 0)), "\n")
    stateManager
      .applyEvent(LspEvent.LspWorkspaceEditRequested(Map(hiddenPath.toUri.toString -> List(edit))))
      .unsafeRunSync()
    val state = stateManager.getCurrentState.unsafeRunSync()
    state.persisted.buffers(hiddenId).document.content.collect() shouldBe "\n" + text
    tokensOf(state, uriOf(state, hiddenId)) shouldBe
      List(token(1, 4, 4, "variable"), token(2, 7, 3, "class"), token(3, 0, 3, "keyword"))
  }
