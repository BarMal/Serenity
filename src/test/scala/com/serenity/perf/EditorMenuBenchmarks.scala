package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.config.AppConfigOps.*
import com.serenity.config.ContextMenuContents
import com.serenity.keystroke.events.{Event, ModalInsertChar, OpenFind, ToggleCommandRunner}
import com.serenity.rope.Balance
import com.serenity.state.manager.EditorMenuFixture
import com.serenity.state.models.{AppState, ContextMenuChain, Damage}
import com.serenity.testkit.StateManagerOwner

/** The editor's context menu over the laptop prose: a right click building it, short and full, and the frames it is
  * drawn in. Two baselines without a menu: the closed frame has nothing to draw, and the closed redraw draws the whole
  * page, which opening or closing a menu did until it drew only what the menu covers (#3429).
  *
  * The palette and Find do the same, and take the caret from the document as well.
  */
private[perf] object EditorMenuBenchmarks:

  given Balance = Balance.default

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val closed = LaptopFrameBenchmarks.proseStateManager()._1.getCurrentState.unsafeRunSync()

    def listing(contents: ContextMenuContents): AppState =
      closed.copy(persisted = closed.persisted.copy(config = closed.persisted.config.withContextMenuContents(contents)))

    def opening(name: String, contents: ContextMenuContents): BenchmarkRunner.Benchmark =
      lazy val before = listing(contents)
      BenchmarkRunner.Benchmark(
        s"state.editor_menu.$name",
        3,
        12,
        () => assert(EditorMenuFixture.opened(before).contextMenuSurface.isDefined, s"$name showed no menu"),
        () => EditorMenuFixture.opened(before)
      )

    def drawing(
      name: String,
      steps: => List[AppState],
      damage: (AppState, AppState) => Damage = SurfaceFrames.changed
    ): BenchmarkRunner.Benchmark =
      lazy val frames = SurfaceFrames(steps, damage, presents = true)
      BenchmarkRunner.Benchmark.building(frames)(
        BenchmarkRunner.Benchmark(
          s"laptop.render.$name.skia_raster",
          2,
          12,
          () =>
            assert(LaptopFrameBenchmarks.hasPixels(frames.next()), s"$name drew nothing")
            assert(frames.sameDocument, s"$name steps between different documents or settings, which redraws the page")
          ,
          () => frames.next()
        )
      )

    /** Before and after `event`, `first` having gone before, in one editor: states of two editors share no buffer, so
      * all of the page differs.
      */
    def eitherSideOf(event: Event, first: List[Event] = Nil): List[AppState] =
      val (manager, _) = LaptopFrameBenchmarks.proseStateManager()
      def after(next: Event): AppState =
        manager.applyEvent(next).unsafeRunSync()
        manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
        manager.getCurrentState.unsafeRunSync()
      first.foreach(after)
      List(manager.getCurrentState.unsafeRunSync(), after(event))

    /** A letter that finds nothing, where nothing was found before it: only the panel changes. */
    def letterIn(panel: Event): List[AppState] =
      eitherSideOf(ModalInsertChar('x'), List(panel, ModalInsertChar('z'), ModalInsertChar('q')))

    def pointedAt(row: Int)(state: AppState): AppState = ContextMenuChain.pointedAt(state, 0, row)

    List(
      opening("open_short", ContextMenuContents.Short),
      opening("open_full", ContextMenuContents.Full),
      drawing("editor_menu.closed_frame_2x", List(closed)),
      drawing("editor_menu.closed_redraw_2x", List(closed), (_, _) => Damage.Everything),
      drawing("editor_menu.open_close_short_2x", List(closed, EditorMenuFixture.opened(closed))), {
        lazy val full = listing(ContextMenuContents.Full)
        drawing("editor_menu.open_close_full_2x", List(full, EditorMenuFixture.opened(full)))
      }, {
        lazy val open = EditorMenuFixture.opened(closed)
        drawing("editor_menu.highlight_short_2x", List(pointedAt(0)(open), pointedAt(1)(open)))
      },
      drawing("palette.open_close_2x", eitherSideOf(ToggleCommandRunner)),
      drawing("find.open_close_2x", eitherSideOf(OpenFind)),
      drawing("palette.letter_2x", letterIn(ToggleCommandRunner)),
      drawing("find.letter_2x", letterIn(OpenFind))
    )
