package com.serenity.state.manager

import cats.Monoid
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, Rope}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import com.serenity.testkit.EditingStateFixtures
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DamageProducerStateChangesSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)

  private def stateWithContent(text: String, cursors: List[CursorPosition] = List(CursorPosition(0, 0))): AppState =
    AppState
      .initial(com.serenity.config.AppConfig.conventional)
      .copy(persisted =
        AppState
          .initial(com.serenity.config.AppConfig.conventional)
          .persisted
          .copy(
            buffers = AppState
              .initial(com.serenity.config.AppConfig.conventional)
              .persisted
              .buffers
              .updated(
                bufferId,
                AppState
                  .initial(com.serenity.config.AppConfig.conventional)
                  .persisted
                  .buffers(bufferId)
                  .copy(
                    document = AppState
                      .initial(com.serenity.config.AppConfig.conventional)
                      .persisted
                      .buffers(bufferId)
                      .document
                      .copy(content = Rope(text)),
                    editing = EditingState(cursors)
                  )
              )
          )
      )

  "DamageProducer.forTransition" should "report no damage when nothing changed" in {
    val state = stateWithContent("alpha\nbeta\ngamma")
    DamageProducer.forTransition(state, state) shouldBe Damage.Nothing
  }

  it should "report the old and new caret cells for a cursor move, plus Chrome since the status row shows it" in {
    val before = stateWithContent("alpha\nbeta\ngamma", cursors = List(CursorPosition(0, 0)))
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(editing = EditingState(List(CursorPosition(2, 3))))
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe
      Damage.Combined(
        Set(Damage.BufferCells(bufferId, 0, 0, Some(1)), Damage.BufferCells(bufferId, 2, 3, Some(4)), Damage.Chrome)
      )
  }

  it should "report no damage when a transition changes nothing about the cursors at all" in {
    val before = stateWithContent("alpha\nbeta\ngamma", cursors = List(CursorPosition(0, 0)))
    DamageProducer.forTransition(before, before) shouldBe Damage.Nothing
  }

  it should "report every old and new caret cell for a multi-cursor move, plus Chrome since the status row shows it" in {
    val before = stateWithContent("alpha\nbeta\ngamma", cursors = List(CursorPosition(0, 0), CursorPosition(1, 0)))
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(editing = EditingState(List(CursorPosition(1, 2), CursorPosition(2, 0))))
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe
      Damage.Combined(
        Set(
          Damage.BufferCells(bufferId, 0, 0, Some(1)),
          Damage.BufferCells(bufferId, 1, 0, Some(1)),
          Damage.BufferCells(bufferId, 1, 2, Some(3)),
          Damage.BufferCells(bufferId, 2, 0, Some(1)),
          Damage.Chrome
        )
      )
  }

  it should "report the spanned rows for a selection change" in {
    // The cursor's own position is its selection's focus (`#1577`), so `before`'s cursor is seeded at that same focus
    // (rather than left at the document origin) to isolate this transition to the selection changing -- otherwise the
    // cursor's position would also read as having moved, correctly damaging its own old/new rows too.
    val stateWithCursor = stateWithContent("first\nsecond\nthird\nfourth")
    val before = stateWithCursor.copy(persisted =
      stateWithCursor.persisted.copy(buffers =
        stateWithCursor.persisted.buffers.updated(
          bufferId,
          stateWithCursor.persisted.buffers(bufferId).copy(editing = EditingState(List(CursorPosition(3, 2))))
        )
      )
    )
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(editing =
              EditingStateFixtures(selection = Some(Selection(CursorPosition(1, 0), CursorPosition(3, 2))))
            )
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.BufferRows(bufferId, Set(1, 2, 3))
  }

  it should "report both the old and new selection rows when a selection moves" in {
    val before = stateWithContent("first\nsecond\nthird\nfourth").copy()
    val withSelection = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(editing =
              EditingStateFixtures(selection = Some(Selection(CursorPosition(0, 0), CursorPosition(0, 5))))
            )
        )
      )
    )
    val after = withSelection.copy(persisted =
      withSelection.persisted.copy(buffers =
        withSelection.persisted.buffers.updated(
          bufferId,
          withSelection.persisted
            .buffers(bufferId)
            .copy(editing =
              EditingStateFixtures(selection = Some(Selection(CursorPosition(2, 0), CursorPosition(2, 5))))
            )
        )
      )
    )

    // The selection's focus is this buffer's cursor position (`#1577`), and it moves from row 0 to row 2 along with
    // the selection here -- a real cursor move, not just a selection change -- so Chrome (the gutter's current-line
    // indicator) is correctly damaged too, alongside the selection's own old/new rows.
    DamageProducer.forTransition(withSelection, after) shouldBe Damage.Combined(
      Set(Damage.BufferRows(bufferId, Set(0, 2)), Damage.Chrome)
    )
  }

  it should "report the spanned rows when a document comment is added" in {
    val before  = stateWithContent("first\nsecond\nthird\nfourth")
    val comment = DocumentComment(CursorPosition(1, 0), CursorPosition(2, 3), "note")
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(annotations = before.persisted.buffers(bufferId).annotations.copy(documentComments = List(comment)))
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.BufferRows(bufferId, Set(1, 2))
  }

  it should "report the cells an LSP diagnostic added for the buffer's URI covers" in {
    val before = stateWithContent("first\nsecond\nthird\nfourth")
    val uri    = SpellChecker.diagnosticsUri(before.persisted.buffers(bufferId))
    val diagnostic = Diagnostic(
      LspRange(LspPosition(2, 0), LspPosition(2, 5)),
      Some(DiagnosticSeverity.Warning),
      "unused value",
      Some("benchmark")
    )
    val after = before.copy(runtime =
      before.runtime.copy(languageService =
        before.runtime.languageService.copy(diagnosticsState =
          before.runtime.languageService.diagnosticsState
            .copy(diagnostics =
              before.runtime.languageService.diagnosticsState.diagnostics
                .updated(uri, LineDiagnostics.of(List(diagnostic)))
            )
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.BufferCells(bufferId, 2, 0, Some(5))
  }

  it should "report every row (plus Chrome, since the status row shows the language) on a language change" in {
    val before = stateWithContent("first\nsecond\nthird")
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(document = before.persisted.buffers(bufferId).document.copy(language = Some(LanguageId.Scala)))
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe
      Damage.Combined(Set(Damage.BufferAll(bufferId), Damage.Chrome))
  }

  it should
    "report every row on a scroll, and no Chrome, since line numbers repaint with their rows" in {
      val before = stateWithContent("first\nsecond\nthird")
      val after = before.copy(persisted =
        before.persisted.copy(buffers =
          before.persisted.buffers.updated(
            bufferId,
            before.persisted.buffers(bufferId).copy(viewport = Viewport.default.copy(topLine = 1))
          )
        )
      )

      DamageProducer.forTransition(before, after) shouldBe Damage.BufferScrolled(bufferId)
    }

  it should "report every row, not a scroll, when the viewport is resized or scrolled sideways" in {
    val before = stateWithContent("first\nsecond\nthird")
    def withViewport(change: Viewport => Viewport) =
      before.copy(persisted =
        before.persisted.copy(buffers =
          before.persisted.buffers.updated(
            bufferId,
            before.persisted.buffers(bufferId).copy(viewport = change(before.persisted.buffers(bufferId).viewport))
          )
        )
      )

    DamageProducer.forTransition(before, withViewport(_.copy(leftColumn = 4))) shouldBe Damage.BufferAll(bufferId)
    DamageProducer.forTransition(before, withViewport(_.copy(visibleLines = 3))) shouldBe Damage.BufferAll(bufferId)
  }

  it should "report nothing when only the placement of the viewport changes, since nothing painted depends on it" in {
    val before = stateWithContent("first\nsecond\nthird")
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(viewport =
              before.persisted.buffers(bufferId).viewport.copy(placement = ViewportPlacement.FollowCaret)
            )
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.Nothing
  }

  it should "report no damage from scrolling when the viewport does not actually change" in {
    val before = stateWithContent("first\nsecond\nthird")
    DamageProducer.forTransition(before, before) shouldBe Damage.Nothing
  }

  it should
    "report Everything when the syntax-highlighting setting toggles, since it recolors every buffer's own content" in {
      val before = stateWithContent("alpha")
      val after = before.copy(persisted =
        before.persisted.copy(config =
          before.persisted.config.withSyntaxHighlighting(
            !before.persisted.config.languageToolsConfig.syntaxHighlightingEnabled
          )
        )
      )

      DamageProducer.forTransition(before, after) shouldBe Damage.Everything
    }

  private def withConfig(state: AppState, update: com.serenity.config.AppConfig => com.serenity.config.AppConfig) =
    state.copy(persisted = state.persisted.copy(config = update(state.persisted.config)))

  it should "report only the status row, not Everything, when the pinned status line's segments change (#1934)" in {
    val before = stateWithContent("alpha")
    val after  = withConfig(before, _.withStatusLineSegments(List(com.serenity.config.StatusSegment.WordCount)))

    DamageProducer.forTransition(before, after) shouldBe Damage.Chrome
  }

  it should "report Everything when the status line stops being pinned, since the layout changes (#1934)" in {
    val before = stateWithContent("alpha")
    val after  = withConfig(before, _.withStatusLinePlacement(com.serenity.config.StatusLinePlacement.Off))

    DamageProducer.forTransition(before, after) shouldBe Damage.Everything
  }

  it should "report nothing when the config is replaced by an equal one (#1934)" in {
    val before = stateWithContent("alpha")
    val after  = withConfig(before, identity)

    DamageProducer.forTransition(before, after) shouldBe Damage.Nothing
  }

  private def floating(id: String, placement: SurfacePlacement = SurfacePlacement.BelowCursor): UiSurface =
    UiSurface(SurfaceId(id), SurfaceContent.Comments(Nil), SurfacePresentation.Floating(None, placement))

  private def showing(state: AppState, surfaces: UiSurface*): AppState =
    state.copy(runtime = state.runtime.copy(uiSurfaces = surfaces.toList))

  private def focusing(state: AppState, focus: Focus): AppState =
    state.copy(persisted = state.persisted.copy(focus = focus))

  private def surfaces(ids: String*): Damage =
    Monoid[Damage].combineAll(ids.map(id => Damage.Surface(SurfaceId(id)): Damage))

  it should "report the floating surface that appears or goes, and no more (#3429)" in {
    val bare = stateWithContent("alpha")
    val open = showing(bare, floating("menu"))

    DamageProducer.forTransition(bare, open) shouldBe surfaces("menu")
    DamageProducer.forTransition(open, bare) shouldBe surfaces("menu")
  }

  it should "report every floating surface when one appears or goes, as the others may move or dim (#3429)" in {
    val one = showing(stateWithContent("alpha"), floating("find"))
    val two = showing(one, floating("find"), floating("menu"))

    DamageProducer.forTransition(one, two) shouldBe surfaces("find", "menu")
    DamageProducer.forTransition(two, one) shouldBe surfaces("find", "menu")
  }

  it should "report Everything when a docked panel, a band across the window or the start page appears" in {
    val bare = stateWithContent("alpha")
    val reshaping = List(
      UiSurface(SurfaceId("outline"), SurfaceContent.Outline(Nil), SurfacePresentation.Docked),
      floating("notice", SurfacePlacement.Strip),
      floating("fallback", SurfacePlacement.TopEdge),
      floating("start").copy(content =
        SurfaceContent.StartPage(com.serenity.app.AppStartup.createStartPage(sessionExists = false))
      )
    )

    reshaping.foreach { surface =>
      withClue(s"${surface.id}: ") {
        DamageProducer.forTransition(bare, showing(bare, surface)) shouldBe Damage.Everything
        DamageProducer.forTransition(showing(bare, surface), bare) shouldBe Damage.Everything
      }
    }
  }

  it should "report the floating surfaces and the document's caret cells when focus passes between them (#3429)" in {
    val inDocument = stateWithContent("alpha\nbeta", cursors = List(CursorPosition(1, 2)))
    val inMenu     = focusing(showing(inDocument, floating("menu")), Focus.Surface(SurfaceId("menu")))
    val expected =
      Monoid[Damage].combineAll(List(surfaces("menu"), Damage.BufferCells(bufferId, 1, 2, Some(3))))

    DamageProducer.forTransition(inDocument, inMenu) shouldBe expected
    DamageProducer.forTransition(inMenu, inDocument) shouldBe expected
  }

  it should "report Everything when focus passes to a docked panel" in {
    val panel      = UiSurface(SurfaceId("outline"), SurfaceContent.Outline(Nil), SurfacePresentation.Docked)
    val inDocument = showing(stateWithContent("alpha"), panel)

    DamageProducer.forTransition(inDocument, focusing(inDocument, Focus.Surface(panel.id))) shouldBe Damage.Everything
  }

  it should "report Damage.Surface scoped to a floating surface when only its own content changes (#1100 stage 3)" in {
    val surface = UiSurface(
      SurfaceId("palette"),
      SurfaceContent.Comments(Nil),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    val bare   = stateWithContent("alpha")
    val before = bare.copy(runtime = bare.runtime.copy(uiSurfaces = List(surface)))
    val after = before.copy(runtime =
      before.runtime.copy(uiSurfaces = List(surface.copy(content = SurfaceContent.Diagnostics(Nil))))
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.Surface(SurfaceId("palette"))
  }

  it should "report Damage.Surface scoped to a pinned panel when only its own content changes (#1100 stage 3)" in {
    val surface = UiSurface(
      SurfaceId("outline"),
      SurfaceContent.Outline(Nil),
      SurfacePresentation.Docked
    )
    val bare   = stateWithContent("alpha")
    val before = bare.copy(runtime = bare.runtime.copy(uiSurfaces = List(surface)))
    val after  = before.copy(runtime = before.runtime.copy(uiSurfaces = List(surface.copy(dismissOnMove = true))))

    DamageProducer.forTransition(before, after) shouldBe Damage.Surface(SurfaceId("outline"))
  }

  it should "report Damage.Surface scoped to an expanded panel when only its own content changes (#1100 stage 3)" in {
    val surface = UiSurface(
      SurfaceId("outline"),
      SurfaceContent.Outline(Nil),
      SurfacePresentation.Docked
    )
    val bare   = stateWithContent("alpha")
    val before = bare.copy(runtime = bare.runtime.copy(uiSurfaces = List(surface)))
    val after  = before.copy(runtime = before.runtime.copy(uiSurfaces = List(surface.copy(dismissOnMove = true))))

    DamageProducer.forTransition(before, after) shouldBe Damage.Surface(SurfaceId("outline"))
  }

  it should "report Everything when a surface's presentation kind changes" in {
    val surface =
      UiSurface(SurfaceId("palette"), SurfaceContent.Comments(Nil), SurfacePresentation.Docked)
    val bare   = stateWithContent("alpha")
    val before = bare.copy(runtime = bare.runtime.copy(uiSurfaces = List(surface)))
    val after = before.copy(runtime =
      before.runtime.copy(uiSurfaces =
        List(surface.copy(presentation = SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)))
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.Everything
  }

  it should "report both floating surfaces when focus moves between two already open (#3429)" in {
    val open = showing(stateWithContent("alpha"), floating("a"), floating("b"))

    DamageProducer.forTransition(
      focusing(open, Focus.Surface(SurfaceId("a"))),
      focusing(open, Focus.Surface(SurfaceId("b")))
    ) shouldBe surfaces("a", "b")
  }

  it should "report no damage from uiSurfaces, modalStack or focus when neither changes" in {
    val surface = UiSurface(
      SurfaceId("palette"),
      SurfaceContent.Comments(Nil),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    val dialog = ModalDialog(SurfaceId("goto"), Modal.TextPrompt(TextPrompt.gotoLine("")), ModalPlacement.Centered)
    val bare   = stateWithContent("alpha")
    val state = bare.copy(
      persisted = bare.persisted.copy(focus = Focus.Modal),
      runtime = bare.runtime.copy(uiSurfaces = List(surface), modalStack = List(dialog))
    )

    DamageProducer.forTransition(state, state) shouldBe Damage.Nothing
  }

  private val activePaneId = PaneId(0)

  it should "report PaneChrome damage when a buffer's dirty flag toggles" in {
    val before = stateWithContent("alpha")
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(document = before.persisted.buffers(bufferId).document.copy(isDirty = true))
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.PaneChrome(activePaneId)
  }

  it should "report the tab strip's Surface damage when a dirty flag toggles with two buffers open" in {
    val single = stateWithContent("alpha")
    val other  = Buffer.fromString(BufferId(7), "other")
    val before = single.copy(persisted =
      single.persisted.copy(
        buffers = single.persisted.buffers.updated(other.id, other),
        bufferOrder = single.persisted.bufferOrder :+ other.id
      )
    )
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          other.id,
          other.copy(document = other.document.copy(isDirty = true))
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.Surface(UiSurface.TabBarSurfaceId)
  }

  it should "report PaneChrome and Chrome damage when a buffer's file path changes, since both header and gutter show it" in {
    val before = stateWithContent("alpha")
    val after = before.copy(persisted =
      before.persisted.copy(buffers =
        before.persisted.buffers.updated(
          bufferId,
          before.persisted
            .buffers(bufferId)
            .copy(document =
              before.persisted.buffers(bufferId).document.copy(filePath = Some(java.nio.file.Path.of("a.txt")))
            )
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe
      Damage.Combined(Set(Damage.PaneChrome(activePaneId), Damage.Chrome))
  }

  it should "report no PaneChrome damage when nothing header-relevant changed" in {
    val before = stateWithContent("alpha")
    val after =
      before.copy(persisted =
        before.persisted.copy(buffers =
          before.persisted.buffers.updated(
            bufferId,
            before.persisted
              .buffers(bufferId)
              .copy(document = before.persisted.buffers(bufferId).document.copy(isNewEmpty = true))
          )
        )
      )

    DamageProducer.forTransition(before, after) shouldBe Damage.Nothing
  }

  it should "report Everything when the layout changes, e.g. a pane is added" in {
    val before   = stateWithContent("alpha")
    val secondId = PaneId(1)
    val after = before.copy(persisted =
      before.persisted.copy(layout =
        before.persisted.layout.copy(
          editorPanes = before.persisted.layout.editorPanes.updated(secondId, EditorPane.withBuffer(secondId, bufferId))
        )
      )
    )

    DamageProducer.forTransition(before, after) shouldBe Damage.Everything
  }
