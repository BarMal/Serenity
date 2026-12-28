package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.MockRenderSurface
import com.serenity.perf.BenchmarkFixtures.{editorState, loremIpsumProse, viewportSize}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.spellcheck.{DictionaryLoader, SpellChecker}
import com.serenity.state.models.{AppState, BufferId, DiagnosticsEditRemap}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{CalculatedLayout, LayoutRect}
import com.serenity.ui.renderer.{RenderContext, RendererPaneSetup}

/** The pane plan of frames that each span a key typed near the top of 300 paragraphs of spell-checked prose and the
  * windowed publish of its check: the frame's visible-line marks are carried through both moves, not looked up again.
  */
private[perf] object VisibleAnnotationsBenchmarks:

  given Balance = Balance.default

  private val bufferId = BufferId(1)
  private val font     = TestFontSpecs.logical("Monospaced", 12)

  /** Frames drawn in turn. The first follows the last with no move between them, so one frame in this many is looked up
    * whole.
    */
  private val Frames = 64

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    lazy val fixture =
      val start  = SpellCheckedTyping.published(editorState(loremIpsumProse(300), None))
      val states = Vector.iterate(start, Frames)(state => SpellCheckedTyping.published(SpellCheckedTyping.keyed(state)))
      val metrics = TestMeasure.cellMetrics(font)
      val caches  = TestMeasure.renderCaches()
      val surface = new MockRenderSurface(viewportSize.width, viewportSize.height, persistentContent = true)
      val context = RenderContext(
        surface = surface,
        layout = CalculatedLayout(editorPanelRect = LayoutRect(0, 0, surface.width, surface.height)),
        codeFont = font,
        textFont = font,
        uiFont = font,
        cellMetrics = metrics,
        uiMetrics = metrics,
        caches = caches
      )
      val scenes = states.map(state => caches.authoritativeScene.forState(state, viewportSize, font, font))
      (states, scenes, context)
    val next = AtomicInteger(0)
    def frame(at: Int) =
      val (states, scenes, context) = fixture
      RendererPaneSetup.prepareEditorPaneRenderPlan(states(at), context, scenes(at))
    List(
      BenchmarkRunner.Benchmark.building(fixture)(
        BenchmarkRunner.Benchmark(
          "render.visible_annotations.edit_and_publish_frame",
          3,
          BenchmarkIterationCounts.Damage,
          () =>
            val (states, _, _) = fixture
            val marked         = states.last.runtime.languageService.diagnosticsState.diagnostics.values.map(_.length)
            assert(marked.sum > 0, "the prose carries no spell marks")
            states.zip(states.tail).foreach { (before, after) =>
              val uri = after.runtime.bufferIndexMemos.uriFor(after.persisted.buffers(bufferId))
              val move = before.annotationIndex(bufferId).zip(after.annotationIndex(bufferId)).flatMap { (was, now) =>
                after.runtime.languageService.diagnosticsState
                  .moveBetween(uri, was.lineDiagnostics, now.lineDiagnostics)
              }
              assert(move.exists(_.shiftedFrom.isEmpty), "a frame's edit and publish are not one carried move")
            }
            assert(frame(Frames - 1).annotations.contains(bufferId), "the plan placed no annotations")
          ,
          () => frame(Math.floorMod(next.getAndIncrement(), Frames))
        )
      )
    )

  /** A key and the check that follows it, as a session types and publishes. */
  private object SpellCheckedTyping:

    private lazy val config = editorState("", None).persisted.config
    private lazy val snapshot =
      DictionaryLoader.loadSnapshot(config.languageToolsConfig.spellCheck, WarmDictionary.cacheFor(config))

    def published(state: AppState): AppState =
      SpellChecker
        .applyIfCurrent(
          state,
          SpellChecker.analyzedEntries(state, snapshot),
          SpellChecker.analysisFingerprints(state, snapshot.fingerprints),
          snapshot.fingerprints
        )
        .withBufferIndexesRefreshed

    /** `state` with an `x` typed at line 10, column 4: the marks below it stay on their lines. */
    def keyed(state: AppState): AppState =
      val held    = state.persisted.buffers(bufferId)
      val content = held.document.content
      val at      = content.lineColumnToOffset(10, 4)
      DiagnosticsEditRemap
        .carried(
          state,
          state.copy(persisted =
            state.persisted.copy(buffers =
              state.persisted.buffers.updated(
                bufferId,
                held.copy(document =
                  held.document.edited(
                    Rope(content.sliceString(0, at) + "x" + content.sliceString(at, content.weight)),
                    ChangeSet.single(content.weight, at, at, "x")
                  )
                )
              )
            )
          )
        )
        .withBufferIndexesRefreshed

end VisibleAnnotationsBenchmarks
