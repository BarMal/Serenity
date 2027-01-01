package com.serenity.state.reducers

import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.manager.CursorViewport
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.TextLayoutSnapshot
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Coverage for opening find/goto-line from editor events and advancing `FindNext` through stored results -- including
  * seeding from existing find state, grapheme-safe match skipping, wrapped-line scrolling to a match, and invalidating
  * stale results after an edit (extracted from the former monolithic `EditorEventReducerSpec`, #1442).
  * `EditorFindEventReducerSpec` covers `OpenReplace` and `FindNext`'s no-op paths, deliberately not duplicated here.
  */
class EditorFindNextSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  "EditorEventReducer" should "open the goto-line modal from editor events even when multiple cursors are active" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("alpha\nbeta")),
              editing = EditingState(List(CursorPosition(0, 1), CursorPosition(1, 2)))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(OpenGotoLine, paneId, initialState).state
    val modalSurface = updatedState.modalSurface

    modalSurface.map(_.content) shouldBe Some(SurfaceContent.ModalWorkflow(Modal.TextPrompt(TextPrompt.gotoLine(""))))
    updatedState.persisted.focus shouldBe Focus.Surface(modalSurface.get.id)
  }

  it should "open find from editor events even when multiple cursors are active" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("alpha\nbeta")),
              editing = EditingState(List(CursorPosition(0, 1), CursorPosition(1, 2)))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(OpenFind, paneId, initialState).state
    val modalSurface = updatedState.modalSurface

    modalSurface.map(_.content) shouldBe Some(
      SurfaceContent.ModalWorkflow(
        Modal.Find(
          TextField.of(""),
          Vector.empty,
          0,
          origin = Some(FindOrigin(CursorPosition(0, 1), initialState.persisted.buffers(bufferId).viewport))
        )
      )
    )
    modalSurface.map(_.presentation) shouldBe Some(
      SurfacePresentation.Floating(Some(CursorPosition(0, 1)), SurfacePlacement.BelowCursor)
    )
    updatedState.persisted.focus shouldBe Focus.Surface(modalSurface.get.id)
  }

  it should "seed find from the active buffer's existing find state" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("alpha\nbeta\nalpha")),
              editing = EditingState(List(CursorPosition(2, 0))),
              findState = Some(FindState("alpha", Vector(FindResult(0, 0), FindResult(2, 0)), 1))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(OpenFind, paneId, initialState).state
    val modalSurface = updatedState.modalSurface

    modalSurface.map(_.content) shouldBe Some(
      SurfaceContent.ModalWorkflow(
        Modal.Find(
          TextField.of("alpha"),
          Vector(FindResult(0, 0), FindResult(2, 0)),
          1,
          origin = Some(FindOrigin(CursorPosition(2, 0), initialState.persisted.buffers(bufferId).viewport))
        )
      )
    )
    modalSurface.map(_.presentation) shouldBe Some(
      SurfacePresentation.Floating(Some(CursorPosition(2, 0)), SurfacePlacement.BelowCursor)
    )
    updatedState.persisted.focus shouldBe Focus.Surface(modalSurface.get.id)
  }

  it should "advance find-next from the stored query even when multiple cursors are active" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("match alpha\nbeta\nmatch gamma")),
              editing = EditingState(List(CursorPosition(0, 1), CursorPosition(2, 2))),
              findState = Some(FindState("match", Vector(FindResult(0, 0), FindResult(2, 0)), 0)),
              viewport = AppState.initial.persisted.buffers(bufferId).viewport.copy(visibleLines = 2)
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(FindNext, paneId, initialState).state
    val buffer       = updatedState.persisted.buffers(bufferId)

    buffer.editing.cursorPositions shouldBe List(CursorPosition(2, 0))
    buffer.findState shouldBe Some(FindState("match", Vector(FindResult(0, 0), FindResult(2, 0)), 1))
  }

  it should "advance find-next through multiple occurrences on one line by column" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("needle then needle")),
              editing = EditingState(List(CursorPosition(0, 0))),
              findState = Some(FindState("needle", Vector(FindResult(0, 0), FindResult(0, "needle then ".length)), 0))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(FindNext, paneId, initialState).state
    val buffer       = updatedState.persisted.buffers(bufferId)

    buffer.editing.cursorPositions shouldBe List(CursorPosition(0, "needle then ".length))
    buffer.findState shouldBe Some(
      FindState("needle", Vector(FindResult(0, 0), FindResult(0, "needle then ".length)), 1)
    )
  }

  it should "drop find-next matches that split a grapheme cluster" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("cafe\u0301!")),
              editing = EditingState(List(CursorPosition(0, 0))),
              findState = Some(FindState("\u0301", Vector(FindResult(0, 4)), 0))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(FindNext, paneId, initialState).state
    val buffer       = updatedState.persisted.buffers(bufferId)

    buffer.findState shouldBe None
    buffer.editing.cursorPositions shouldBe List(CursorPosition(0, 0))
  }

  it should "drop find-next matches that split a regional-indicator flag pair" in {
    val paneId         = PaneId(0)
    val bufferId       = BufferId(0)
    val flag           = "\uD83C\uDDFA\uD83C\uDDF8"
    val firstIndicator = flag.substring(0, 2)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope(s"a$flag!")),
              editing = EditingState(List(CursorPosition(0, 0))),
              findState = Some(FindState(firstIndicator, Vector(FindResult(0, 1)), 0))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(FindNext, paneId, initialState).state
    val buffer       = updatedState.persisted.buffers(bufferId)

    buffer.findState shouldBe None
    buffer.editing.cursorPositions shouldBe List(CursorPosition(0, 0))
  }

  it should "scroll wrapped text to the selected find-next visual row" in {
    val paneId       = PaneId(0)
    val bufferId     = BufferId(0)
    val prefix       = List.fill(80)("wrapped").mkString(" ")
    val content      = s"first $prefix needle"
    val needleColumn = content.indexOf("needle")
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document =
                AppState.initial.persisted.buffers(bufferId).document.copy(content = com.serenity.rope.Rope(content)),
              editing = EditingState(List(CursorPosition(0, 0))),
              findState = Some(FindState("needle", Vector(FindResult(0, needleColumn)), 0)),
              viewport = Viewport(0, 0, visibleLines = 3, visibleColumns = 12)
            )
        )
      )
    )

    val reducedState = EditorEventReducer.reduce(FindNext, paneId, initialState).state
    val updatedState = CursorViewport.ensureVisibleCursors(initialState, reducedState)
    val buffer       = updatedState.persisted.buffers(bufferId)
    val cursor       = buffer.editing.cursorPositions.head
    val font = com.serenity.ui.fonts.FontLoader.previewTextSpec(updatedState.persisted.config.editorConfig.fontConfig)
    val wrapPx =
      TextLayoutSnapshot.gridWrapWidthPx(
        buffer.viewport.visibleColumns,
        updatedState.persisted.config.editorConfig.fontConfig,
        TestMeasure.layoutMemos()
      )
    val snapshot =
      TextLayoutSnapshot.fromBuffer(buffer, wrapPx, font, wrapCache = TestMeasure.wrapCache())

    cursor shouldBe CursorPosition(0, needleColumn)
    buffer.viewport.topLine shouldBe 0
    buffer.viewport.topVisualLine should be > 0
    withClue(
      s"viewport=${buffer.viewport} cursor=$cursor visualLines=${snapshot.visualLines.map(line => (line.startColumn, line.endColumn))}"
    ) {
      snapshot.visualLines.exists(line =>
        line.bufferLine == cursor.line && cursor.column >= line.startColumn && cursor.column <= line.endColumn
      ) shouldBe true
    }
  }

  it should "carry stored find results with their text through the commit after text is inserted" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("needle\nneedle")),
              editing = EditingState(List(CursorPosition(0, 0))),
              findState = Some(FindState("needle", Vector(FindResult(0, 0), FindResult(1, 0)), 0))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(InsertChar('x'), paneId, initialState).state
    val buffer       = updatedState.persisted.buffers(bufferId)

    buffer.document.content.collect() shouldBe "xneedle\nneedle"
    FindResultsEditRemap
      .carried(initialState, updatedState)
      .persisted
      .buffers(bufferId)
      .findState
      .map(_.results) shouldBe
      Some(Vector(FindResult(0, 1), FindResult(1, 0)))
  }

  it should "paint no stored find result once an edit removes the last match" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document =
                AppState.initial.persisted.buffers(bufferId).document.copy(content = com.serenity.rope.Rope("needle")),
              editing = EditingState(List(CursorPosition(0, "needle".length))),
              findState = Some(FindState("needle", Vector(FindResult(0, 0)), 0))
            )
        )
      )
    )

    val afterFirstDelete = EditorEventReducer.reduce(DeleteBackward, paneId, initialState).state
    val buffer           = afterFirstDelete.persisted.buffers(bufferId)

    buffer.document.content.collect() shouldBe "needl"
    val carried = FindResultsEditRemap.carried(initialState, afterFirstDelete).persisted.buffers(bufferId)
    carried.findState.fold(Map.empty[Int, List[FindHighlight]])(
      FindHighlights.onLines(carried.document.content, _, Set(0))
    ) shouldBe empty
  }

  it should "never land find-next on a stored result whose text no longer equals the query" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    // Results recorded against "needle\nneedle"; the second line has since become "noodle" through an edit path that
    // did not clear the find state, and a new "needle" line has appeared below it.
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("needle\nnoodle\nneedle")),
              editing = EditingState(List(CursorPosition(0, 0))),
              findState = Some(FindState("needle", Vector(FindResult(0, 0), FindResult(1, 0)), 0))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(FindNext, paneId, initialState).state
    val buffer       = updatedState.persisted.buffers(bufferId)
    val cursor       = buffer.editing.cursorPositions.head
    val cursorOffset = buffer.document.content.lineColumnToOffset(cursor.line, cursor.column)

    buffer.document.content.sliceString(cursorOffset, cursorOffset + "needle".length) shouldBe "needle"
    cursor shouldBe CursorPosition(2, 0)
    buffer.findState shouldBe Some(FindState("needle", Vector(FindResult(0, 0), FindResult(2, 0)), 1))
  }

  it should "clear find state when find-next finds no stored result still matching and none left to re-find" in {
    val paneId   = PaneId(0)
    val bufferId = BufferId(0)
    val initialState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document = AppState.initial.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope("noodle\nnoodle")),
              editing = EditingState(List(CursorPosition(0, 3))),
              findState = Some(FindState("needle", Vector(FindResult(0, 0), FindResult(1, 0)), 0))
            )
        )
      )
    )

    val updatedState = EditorEventReducer.reduce(FindNext, paneId, initialState).state
    val buffer       = updatedState.persisted.buffers(bufferId)

    buffer.findState shouldBe None
    buffer.editing.cursorPositions shouldBe List(CursorPosition(0, 3))
  }
