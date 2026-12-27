package com.serenity.ui.renderer

import cats.data.NonEmptyList
import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.document.KeywordHighlights
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.{MockRenderSurface, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame's comments, diagnostics and keyword highlights are what they were before a buffer with none of them stopped
  * reading which lines are shown, and before a buffer's were kept from frame to frame while its shown lines and its
  * annotations stayed the same. The reference is the per-frame working-out as it was, and the frames run on one
  * persisting surface, so a kept answer that should have been worked out again shows.
  */
class VisibleAnnotationsEquivalenceSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val monoFont     = TestFontSpecs.logical("Monospaced", 12)
  private val cellMetrics  = TestMeasure.cellMetrics(monoFont)
  private val viewportSize = ViewportSize(160, 20)
  private val paneId       = PaneId(0)
  private val bufferId     = BufferId(1)
  private val content      = (0 until 400).map(i => f"L$i%03d lorem ipsum").mkString("\n")

  private def diagnosticOn(line: Int): Diagnostic =
    Diagnostic(
      range = LspRange(LspPosition(line, 0), LspPosition(line, 4)),
      severity = Some(DiagnosticSeverity.Warning),
      message = "Possible spelling issue",
      source = Some(SpellChecker.Source),
      code = Some("unknown-word")
    )

  private def commentOn(line: Int, resolved: Boolean = false): DocumentComment =
    DocumentComment(CursorPosition(line, 0), CursorPosition(line, 4), "note", id = CommentId(line), resolved = resolved)

  private def stateWith(
    columnMode: Boolean,
    text: String = content,
    comments: List[DocumentComment] = Nil,
    diagnostics: List[Diagnostic] = Nil,
    keyword: Option[String] = None,
    showResolved: Boolean = true
  ): AppState =
    val plain = Buffer.fromString(bufferId, text)
    val buffer = plain.copy(annotations =
      plain.annotations.copy(
        documentComments = comments,
        notes = keyword.fold(Map.empty[NoteKey, Notes])(term => Map(NoteKey.Keyword(term) -> Notes(BufferId(9))))
      )
    )
    val base = AppState.initial
    base.copy(
      persisted = base.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.light,
        config = AppConfig.default.withoutStatusLine
          .withLineNumbers(false)
          .withWordWrap(true)
          .withColumnMode(columnMode)
          .withWrapColumn(WrapColumn.Cells(20))
          .withColumnGap(2)
      ),
      runtime = base.runtime.copy(
        languageService = LanguageServiceState(diagnosticsState =
          DiagnosticsState(diagnostics = Map(SpellChecker.diagnosticsUri(buffer) -> LineDiagnostics.of(diagnostics)))
        ),
        notesPane = keyword.map(_ => NotesPane(PaneId(5), paneId)),
        keywordHighlightsVisible = keyword.nonEmpty,
        resolvedCommentsVisible = showResolved
      )
    )

  private def withCaret(state: AppState, line: Int): AppState =
    val buffer = state.persisted.buffers(bufferId)
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updated(
          bufferId,
          buffer.withCursorList(NonEmptyList.one(Cursor(CursorPosition(line, 1))))
        )
      )
    )

  /** `state` after replacing `from` until `to` in its buffer with `insert`, the diagnostics carried as an edit carries
    * them, with the move that says which lines they moved on.
    */
  private def edited(state: AppState, from: Int, to: Int, insert: String): AppState =
    val buffer  = state.persisted.buffers(bufferId)
    val text    = buffer.document.content
    val change  = ChangeSet.single(text.weight, from, to, insert)
    val updated = Rope(text.sliceString(0, from) + insert + text.sliceString(to, text.weight))
    val next = state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updated(bufferId, buffer.copy(document = buffer.document.edited(updated, change)))
      )
    )
    DiagnosticsEditRemap.carried(state, next).withBufferIndexesRefreshed

  /** `state` after its check republished `line`'s marks as `found`, the way a windowed publish records it. */
  private def published(state: AppState, line: Int, found: List[Diagnostic]): AppState =
    val uri     = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))
    val held    = state.runtime.languageService.diagnosticsState
    val current = held.diagnostics.getOrElse(uri, LineDiagnostics.empty)
    val carry   = current.replacingLines(line, line, found)
    val recorded = held
      .recordingMove(uri, DiagnosticsMove(current, carry.diagnostics, carry.lines, Some(carry.retouched)))
      .copy(diagnostics = held.diagnostics.updated(uri, carry.diagnostics))
    state
      .copy(runtime =
        state.runtime.copy(languageService = state.runtime.languageService.copy(diagnosticsState = recorded))
      )
      .withBufferIndexesRefreshed

  private def offsetOf(state: AppState, line: Int, column: Int): Int =
    state.persisted.buffers(bufferId).document.content.toString.linesIterator.take(line).map(_.length + 1).sum + column

  /** One persisting surface for a run of frames, as a window has. */
  final private class Frames:
    private val caches  = TestMeasure.renderCaches()
    private val surface = new MockRenderSurface(viewportSize.width, viewportSize.height, true)

    private val context = RenderContext(
      surface = surface,
      layout = CalculatedLayout(editorPanelRect = LayoutRect(0, 0, surface.width, surface.height)),
      codeFont = monoFont,
      textFont = monoFont,
      uiFont = monoFont,
      cellMetrics = cellMetrics,
      uiMetrics = cellMetrics,
      caches = caches
    )

    def annotationsAndReference(state: AppState): (BufferRenderAnnotations, BufferRenderAnnotations) =
      val scene = caches.authoritativeScene.forState(state, viewportSize, monoFont, monoFont)
      val plan  = RendererPaneSetup.prepareEditorPaneRenderPlan(state, context, scene)
      plan.annotations(bufferId) -> reference(state, plan)

  /** The comments, diagnostics and keyword highlights as `visibleAnnotations` worked them out before. */
  private def reference(state: AppState, plan: EditorPaneRenderPlan): BufferRenderAnnotations =
    val visibleLines = plan.snapshots
      .get(paneId)
      .toList
      .flatMap { snapshot =>
        snapshot.visualLines.map(_.bufferLine) ++
          plan.columnSnapshotsFor(paneId).flatMap(_.snapshot.visualLines.map(_.bufferLine))
      }
      .toSet
    val cached   = state.annotationIndex(bufferId).getOrElse(AnnotationLineIndex.from(Nil, LineDiagnostics.empty))
    val comments = cached.commentsByLine(visibleLines)
    val shown =
      if state.runtime.resolvedCommentsVisible then comments
      else comments.view.mapValues(_.filterNot(_.resolved)).filter((_, kept) => kept.nonEmpty).toMap
    BufferRenderAnnotations(
      shown,
      RendererPaneSetup.visibleAnnotationLines(visibleLines, cached.diagnosticsByLine),
      SemanticTokensAvailability.Pending,
      Map.empty,
      KeywordHighlights.onLines(
        state.persisted.buffers(bufferId).document.content,
        KeywordHighlights.paintedTerms(state, bufferId),
        visibleLines
      )
    )

  private def sameAsReference(frames: Frames, state: AppState, label: String): BufferRenderAnnotations =
    val (drawn, expected) = frames.annotationsAndReference(state)
    withClue(s"$label: ") {
      drawn.commentsByLine shouldBe expected.commentsByLine
      drawn.diagnosticsByLine shouldBe expected.diagnosticsByLine
      drawn.keywordsByLine shouldBe expected.keywordsByLine
    }
    drawn

  "A buffer with nothing to place on its lines" should "show no comments, diagnostics or keywords" in
    Seq(true, false).foreach { columnMode =>
      val frames = Frames()
      val drawn  = sameAsReference(frames, stateWith(columnMode), s"column mode $columnMode")
      drawn.commentsByLine shouldBe empty
      drawn.diagnosticsByLine shouldBe empty
      drawn.keywordsByLine shouldBe empty
    }

  "A buffer's annotations, frame after frame" should "be what the per-frame working-out gave as each input changes" in
    Seq(true, false).foreach { columnMode =>
      val frames = Frames()
      val annotated = stateWith(
        columnMode,
        comments = List(commentOn(2), commentOn(5, resolved = true)),
        diagnostics = List(diagnosticOn(3))
      )
      val first = sameAsReference(frames, annotated, "annotated")
      first.commentsByLine.keySet should contain allOf (2, 5)
      first.diagnosticsByLine.keySet should contain(3)

      sameAsReference(frames, withCaret(annotated, 4), "the caret moved")
      sameAsReference(frames, withCaret(annotated, 6), "the caret moved again")
      val hidingResolved = sameAsReference(
        frames,
        stateWith(
          columnMode,
          comments = List(commentOn(2), commentOn(5, resolved = true)),
          diagnostics = List(diagnosticOn(3)),
          showResolved = false
        ),
        "resolved comments hidden"
      )
      hidingResolved.commentsByLine.keySet should not contain 5
      val moved = sameAsReference(
        frames,
        stateWith(columnMode, comments = List(commentOn(2)), diagnostics = List(diagnosticOn(7))),
        "a diagnostic moved"
      )
      moved.diagnosticsByLine.keySet should contain(7)
      sameAsReference(frames, stateWith(columnMode), "every annotation gone").diagnosticsByLine shouldBe empty
    }

  it should "find keywords again when the text they are found in changes" in
    Seq(true, false).foreach { columnMode =>
      val frames = Frames()
      val before = sameAsReference(frames, stateWith(columnMode, keyword = Some("zephyr")), "no occurrence")
      before.keywordsByLine shouldBe empty
      val after = sameAsReference(
        frames,
        stateWith(columnMode, text = content.replaceFirst("L001 lorem", "L001 zephyr"), keyword = Some("zephyr")),
        "an occurrence typed"
      )
      after.keywordsByLine.keySet shouldBe Set(1)
    }

  it should "be what the per-frame working-out gave as typing, Enter and joins move the marks under them" in
    Seq(true, false).foreach { columnMode =>
      val frames = Frames()
      val marked = stateWith(
        columnMode,
        comments = List(commentOn(0)),
        diagnostics = (0 until 400 by 3).map(diagnosticOn).toList
      ).withBufferIndexesRefreshed
      sameAsReference(frames, marked, "marked")
      val steps: List[(String, AppState => AppState)] = List(
        "a letter typed into line 1" -> (state => edited(state, offsetOf(state, 1, 6), offsetOf(state, 1, 6), "x")),
        "another letter"             -> (state => edited(state, offsetOf(state, 1, 7), offsetOf(state, 1, 7), "y")),
        "Enter above the marks"      -> (state => edited(state, offsetOf(state, 2, 0), offsetOf(state, 2, 0), "\n")),
        "a letter on the new line"   -> (state => edited(state, offsetOf(state, 2, 0), offsetOf(state, 2, 0), "z")),
        "a join of lines 3 and 4"    -> (state => edited(state, offsetOf(state, 4, 0) - 1, offsetOf(state, 4, 0), "")),
        "a letter after the join"    -> (state => edited(state, offsetOf(state, 3, 2), offsetOf(state, 3, 2), "w")),
        "Enter in mid line"          -> (state => edited(state, offsetOf(state, 5, 3), offsetOf(state, 5, 3), "\n")),
        "the marked word cut"        -> (state => edited(state, offsetOf(state, 7, 0), offsetOf(state, 7, 4), ""))
      )
      steps.foldLeft(marked) {
        case (state, (label, step)) =>
          val next = step(state)
          sameAsReference(frames, next, label)
          next
      }
    }

  it should "carry the marks through a frame that spans a key's edit and its check's publish" in
    Seq(true, false).foreach { columnMode =>
      val frames = Frames()
      val marked = stateWith(
        columnMode,
        diagnostics = (0 until 400 by 3).map(diagnosticOn).toList
      ).withBufferIndexesRefreshed
      val before = sameAsReference(frames, marked, "marked")
      val typed  = edited(marked, offsetOf(marked, 3, 2), offsetOf(marked, 3, 2), "x")
      val after =
        sameAsReference(frames, published(typed, 3, List(diagnosticOn(3))), "a marked word typed into and checked")

      typed.runtime.languageService.diagnosticsState.diagnostics should not equal
        marked.runtime.languageService.diagnosticsState.diagnostics
      after.diagnosticsByLine.keySet should contain(3)
      withClue("a line neither move touched keeps last frame's marks rather than looking them up again: ") {
        after.diagnosticsByLine(6) should be theSameInstanceAs before.diagnosticsByLine(6)
      }
    }
