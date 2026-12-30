package com.serenity.state.manager

import java.nio.file.Path

import _root_.io.circe.parser.decode
import _root_.io.circe.syntax.*
import com.serenity.DockedPanelFixtures
import com.serenity.command.{CommandIntent, CommandRegistry, ViewIntent}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import com.serenity.ui.layout.{*, given}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4c: Toggle Outline Scope switches the docked outline between the document and its book, and the session keeps
  * the choice.
  */
class OutlineScopeSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val panelId = SurfaceId("panel")
  private val first   = Path.of("/books/night/01.md")
  private val second  = Path.of("/books/night/02.md")

  private val book = BookOutline(
    first.getParent,
    Vector(
      BookSource(first, None, Right(Nil)),
      BookSource(second, None, Right(List(Symbol("Night", SymbolKind.Heading, Location(0, 0), level = Some(1)))))
    )
  )

  private def withOutline(scope: OutlineScope): (AppState, Buffer) =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(AppState.initial)
    val fresh              = Buffer.fromString(bufferId, "# Arrival\none\n")
    val buffer =
      fresh.copy(document = fresh.document.copy(language = Some(LanguageId.Markdown), filePath = Some(first)))
    val state = EditorState.rebalancePanes(
      opened.copy(
        persisted = opened.persisted.copy(buffers = opened.persisted.buffers.updated(bufferId, buffer)),
        runtime = opened.runtime.copy(bookOutline = Some(book))
      ),
      Some(bufferId)
    )
    val own     = PanelSymbolLookup.outlineSymbolsForBuffer(buffer)
    val content = SurfaceContent.Outline(OutlineRows.scoped(state, buffer, own, scope), scope = scope)
    (DockedPanelFixtures.dock(state, panelId, content, PanelPosition.Left, 30), buffer)

  private def outline(state: AppState): SurfaceContent.Outline =
    state
      .surfaceById(panelId)
      .map(_.content)
      .collect { case outline: SurfaceContent.Outline => outline }
      .getOrElse(fail("no outline"))

  "Toggling the scope" should "list the book, then the document again" in {
    val (state, buffer) = withOutline(OutlineScope.Document)
    val own             = PanelSymbolLookup.outlineSymbolsForBuffer(buffer)

    val toBook = PanelContentSync.withOutlineScopeToggled(state)
    outline(toBook).scope shouldBe OutlineScope.Book
    outline(toBook).symbols shouldBe OutlineRows.scoped(toBook, buffer, own, OutlineScope.Book)

    val back = PanelContentSync.withOutlineScopeToggled(toBook)
    outline(back).scope shouldBe OutlineScope.Document
    outline(back).symbols shouldBe own
  }

  it should "be offered as Toggle Outline Scope" in {
    val command =
      CommandRegistry.withToggleUI.findCommand("toggle-outline-scope").getOrElse(fail("missing toggle-outline-scope"))
    command.intent shouldBe CommandIntent.View(ViewIntent.ToggleOutlineScope)
    command.label shouldBe "Toggle Outline Scope"
  }

  "The session" should "keep the book scope" in {
    val (state, _) = withOutline(OutlineScope.Book)
    val surface    = state.surfaceById(panelId).getOrElse(fail("no outline"))

    val saved = SessionPinnedPanel.fromSurface(surface, state).getOrElse(fail("not saved"))
    decode[SessionPinnedPanel](saved.asJson.noSpaces).map(_.toUiSurface(panelId).content) match
      case Right(outline: SurfaceContent.Outline) => outline.scope shouldBe OutlineScope.Book
      case other                                  => fail(s"expected an outline, got $other")
  }

  it should "read an outline saved before it had a scope as the document's" in {
    decode[SessionPanelContent]("""{"Outline":{"symbols":[]}}""") shouldBe Right(SessionPanelContent.Outline(Nil))
    SessionPanelContent.Outline(Nil).scope shouldBe OutlineScope.Document
  }
