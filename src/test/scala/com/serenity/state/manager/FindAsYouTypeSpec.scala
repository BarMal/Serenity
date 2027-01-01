package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.app.AppStartup
import com.serenity.config.AppConfig
import com.serenity.config.AppConfigOps.*
import com.serenity.keystroke.events.*
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, EditorEventReducer, ModalEventReducer, WorkflowEffect}
import com.serenity.testkit.{AwaitCondition, ManualDelayClock, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.widget.TextField
import com.serenity.{FindModalFixtures, StateManagerTestSupport}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Find as you type: while the query is typed the view goes to the nearest match ahead of the caret, which stays where
  * it was; once the query settles every match is highlighted; Enter takes the caret to the match on screen, and Escape
  * before that puts the view back where find opened.
  */
class FindAsYouTypeSpec extends AnyFlatSpec with Matchers with FindModalFixtures:

  private val bufferId = BufferId(0)
  private val findId   = SurfaceId("find")

  /** One line per number, "needle" on lines 5, 60 and 80, the caret on line 10, a 20-line view at the top. */
  private val content = (0 until 100)
    .map(line => if Set(5, 60, 80).contains(line) then s"line $line needle" else s"line $line")
    .mkString("\n")

  private val caret   = CursorPosition(10, 2)
  private val topView = Viewport(0, 0, 20, 80)
  private val hits    = Vector(FindResult(5, 7), FindResult(60, 8), FindResult(80, 8))

  private def typed(state: AppState, text: String): AppState =
    text.foldLeft(state)((current, char) =>
      ModalEventReducer.reduce(ModalType.Find, ModalInsertChar(char), current).state
    )

  private def request(state: AppState, purpose: FindSearchPurpose): FindSearchRequest =
    val find   = modal(state)
    val buffer = state.persisted.buffers(bufferId)
    val at     = buffer.editing.cursorPositions.head
    FindSearchRequest(
      findId,
      bufferId,
      find.query.text,
      buffer.document.content,
      find.options,
      buffer.document.content.lineColumnToOffset(at.line, at.column),
      purpose
    )

  private def searched(state: AppState, purpose: FindSearchPurpose): (FindSearchRequest, AppState) =
    val asked   = request(state, purpose)
    val limit   = if purpose == FindSearchPurpose.Preview then 1 else FindSearch.MatchLimit
    val matches = FindSearch.search(asked.content, asked.query, asked.options, asked.anchor, limit)
    asked -> EffectResult.applyIfCurrent(state, EffectResult.FindSearchCompleted(asked, matches))

  /** The result the search posts once the page `landed` would show for `shown` has been laid out. */
  private def laidOut(asked: FindSearchRequest, shown: FindResult, landed: AppState): EffectResult =
    EffectResult.FindPreviewLaidOut(asked, shown, landed.persisted.buffers(bufferId).viewport)

  /** A search landing as the effect lands it: a preview's page is laid out before the view goes to it. */
  private def landed(state: AppState, purpose: FindSearchPurpose): AppState =
    val (asked, found) = searched(state, purpose)
    ModalEventReducer
      .shownFindMatch(found)
      .filter(_ => purpose == FindSearchPurpose.Preview)
      .fold(found)(shown => EffectResult.applyIfCurrent(found, laidOut(asked, shown, found)))

  private def modal(state: AppState): Modal.Find =
    activeFindModal(state) match
      case Some(find: Modal.Find) => find
      case other                  => fail(s"no find surface: $other")

  private def opened: AppState =
    val shown = stateWithFindModal("", content, cursor = caret, viewport = topView)
    shown.copy(runtime =
      shown.runtime.copy(uiSurfaces =
        shown.runtime.uiSurfaces.map(surface =>
          surface.copy(content =
            SurfaceContent.ModalWorkflow(
              Modal.Find(TextField(), Vector.empty, 0, origin = Some(FindOrigin(caret, topView)))
            )
          )
        )
      )
    )

  private def showing(state: AppState, line: Int): Boolean =
    val view = state.persisted.buffers(bufferId).viewport
    line >= view.topLine && line < view.topLine + view.visibleLines

  private def caretOf(state: AppState): CursorPosition =
    state.persisted.buffers(bufferId).editing.cursorPositions.head

  "Typing a find query" should "leave the caret where it was and ask for the nearest match, then for all of them" in {
    val result = ModalEventReducer.reduce(ModalType.Find, ModalInsertChar('n'), opened)

    caretOf(result.state) shouldBe caret
    result.effects.collect { case AppEffect.Workflow(WorkflowEffect.RefreshFind(asked)) => asked.purpose } shouldBe
      List(FindSearchPurpose.Preview, FindSearchPurpose.Seed)
  }

  it should "show the nearest match ahead of the caret once its preview lands, moving the view and not the caret" in {
    val previewed = landed(typed(opened, "needle"), FindSearchPurpose.Preview)

    caretOf(previewed) shouldBe caret
    modal(previewed).preview shouldBe Some(FindResult(60, 8))
    modal(previewed).results shouldBe Vector.empty
    previewed.persisted.buffers(bufferId).findState shouldBe Some(FindState("needle", Vector(FindResult(60, 8)), 0))
    showing(previewed, 60) shouldBe true
  }

  it should "leave the view where it was when the preview lands, and move it once the page there is laid out" in {
    val typedState      = typed(opened, "needle")
    val (asked, landed) = searched(typedState, FindSearchPurpose.Preview)
    val shown           = ModalEventReducer.shownFindMatch(landed).getOrElse(fail("no match shown"))

    landed.persisted.buffers(bufferId).viewport shouldBe typedState.persisted.buffers(bufferId).viewport
    showing(EffectResult.applyIfCurrent(landed, laidOut(asked, shown, landed)), 60) shouldBe true
  }

  it should "drop a laid-out page whose match find no longer shows" in {
    val (asked, landed) = searched(typed(opened, "needle"), FindSearchPurpose.Preview)
    val shown           = ModalEventReducer.shownFindMatch(landed).getOrElse(fail("no match shown"))
    val retyped         = typed(landed, "x")

    EffectResult.applyIfCurrent(retyped, laidOut(asked, shown, landed)) shouldBe retyped
  }

  it should "leave a view the writer moved while the page was laid out where they put it" in {
    val (asked, landed) = searched(typed(opened, "needle"), FindSearchPurpose.Preview)
    val shown           = ModalEventReducer.shownFindMatch(landed).getOrElse(fail("no match shown"))
    val buffer          = landed.persisted.buffers(bufferId)
    val scrolled = landed.copy(persisted =
      landed.persisted.copy(buffers =
        landed.persisted.buffers + (bufferId -> buffer.copy(viewport = buffer.viewport.copy(topLine = 30)))
      )
    )

    EffectResult.applyIfCurrent(scrolled, laidOut(asked, shown, landed)) shouldBe scrolled
  }

  it should "wrap to the first match when none lies ahead of the caret" in {
    val shown     = stateWithFindModal("", content, cursor = CursorPosition(90, 0), viewport = Viewport(80, 0, 20, 80))
    val previewed = landed(typed(shown, "needle"), FindSearchPurpose.Preview)

    modal(previewed).preview shouldBe Some(FindResult(5, 7))
    caretOf(previewed) shouldBe CursorPosition(90, 0)
    showing(previewed, 5) shouldBe true
  }

  it should "highlight every match once the query settles, the one on screen current, the caret unmoved" in {
    val settled = landed(landed(typed(opened, "needle"), FindSearchPurpose.Preview), FindSearchPurpose.Seed)

    modal(settled).results shouldBe hits
    modal(settled).currentIndex shouldBe 1
    modal(settled).preview shouldBe None
    settled.persisted.buffers(bufferId).findState shouldBe Some(FindState("needle", hits, 1))
    caretOf(settled) shouldBe caret
    showing(settled, 60) shouldBe true
  }

  it should "not let a preview that lands after the query settled take its highlights away" in {
    val query   = typed(opened, "needle")
    val settled = landed(query, FindSearchPurpose.Seed)

    landed(settled, FindSearchPurpose.Preview) shouldBe settled
  }

  it should "keep the last query's highlights on screen until the next query's land" in {
    val settled = landed(typed(opened, "needl"), FindSearchPurpose.Seed)

    val longer = typed(settled, "e")

    longer.persisted.buffers(bufferId).findState shouldBe Some(FindState("needl", hits, 1))
  }

  "Enter" should "take the caret to the match on screen, and step on from there after" in {
    val settled = landed(typed(opened, "needle"), FindSearchPurpose.Seed)

    val first  = ModalEventReducer.reduce(ModalType.Find, ModalSubmit, settled).state
    val second = ModalEventReducer.reduce(ModalType.Find, ModalSubmit, first).state

    caretOf(first) shouldBe CursorPosition(60, 8)
    caretOf(second) shouldBe CursorPosition(80, 8)
  }

  it should "take the caret to the previewed match before the query has settled" in {
    val previewed = landed(typed(opened, "needle"), FindSearchPurpose.Preview)

    caretOf(ModalEventReducer.reduce(ModalType.Find, ModalSubmit, previewed).state) shouldBe CursorPosition(60, 8)
  }

  it should "step from the caret instead of taking a shown match an edit has moved" in {
    val settled = landed(typed(opened, "needle"), FindSearchPurpose.Seed)
    val edited = settled.copy(persisted =
      settled.persisted.copy(buffers =
        settled.persisted.buffers.updated(
          bufferId,
          settled.persisted
            .buffers(bufferId)
            .copy(document =
              settled.persisted
                .buffers(bufferId)
                .document
                .copy(content = com.serenity.rope.Rope(content.replace("line 60 needle", "line 60 noodle")))
            )
        )
      )
    )

    caretOf(ModalEventReducer.reduce(ModalType.Find, ModalSubmit, edited).state) shouldBe CursorPosition(80, 8)
  }

  "Up before any match is taken" should "take the caret to the match before the one on screen" in {
    val settled = landed(typed(opened, "needle"), FindSearchPurpose.Seed)

    caretOf(ModalEventReducer.reduce(ModalType.Find, ModalNavigate(Direction.Up), settled).state) shouldBe
      CursorPosition(5, 7)
  }

  "Escape" should "put back the view find opened on when no match was taken" in {
    val settled = landed(typed(opened, "needle"), FindSearchPurpose.Seed)

    val dismissed = ModalEventReducer.reduce(ModalType.Find, ModalDismiss, settled).state

    dismissed.modalSurface shouldBe None
    dismissed.persisted.buffers(bufferId).viewport shouldBe topView
    caretOf(dismissed) shouldBe caret
  }

  it should "leave the caret and view where Enter took them" in {
    val taken = CursorViewport.ensureVisibleCursors(
      landed(typed(opened, "needle"), FindSearchPurpose.Seed),
      ModalEventReducer
        .reduce(
          ModalType.Find,
          ModalSubmit,
          landed(typed(opened, "needle"), FindSearchPurpose.Seed)
        )
        .state
    )

    val dismissed = ModalEventReducer.reduce(ModalType.Find, ModalDismiss, taken).state

    caretOf(dismissed) shouldBe CursorPosition(60, 8)
    dismissed.persisted.buffers(bufferId).viewport shouldBe taken.persisted.buffers(bufferId).viewport
  }

  "Opening find" should "remember the caret and view it opened on" in {
    val plain = AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(buffers =
        AppState.initial.persisted.buffers.updated(
          bufferId,
          AppState.initial.persisted
            .buffers(bufferId)
            .copy(
              document =
                AppState.initial.persisted.buffers(bufferId).document.copy(content = com.serenity.rope.Rope(content)),
              editing = EditingState(List(caret)),
              viewport = topView
            )
        )
      )
    )

    val shown = EditorEventReducer.reduce(OpenFind, PaneId(0), plain).state

    modal(shown).origin shouldBe Some(FindOrigin(caret, topView))
  }

  "With live search off, find" should "search only on Enter, and take the caret to the first match ahead" in {
    val off = opened.copy(persisted = opened.persisted.copy(config = opened.persisted.config.withFindLiveSearch(false)))

    val query    = ModalEventReducer.reduce(ModalType.Find, ModalInsertChar('n'), off)
    val needle   = typed(off, "needle")
    val entered  = ModalEventReducer.reduce(ModalType.Find, ModalSubmit, needle)
    val searched = landed(entered.state, FindSearchPurpose.Seed)

    query.effects shouldBe Nil
    entered.effects.collect { case AppEffect.Workflow(WorkflowEffect.RefreshFind(asked)) => asked.purpose } shouldBe
      List(FindSearchPurpose.Seed)
    caretOf(searched) shouldBe CursorPosition(60, 8)
  }

  "The find panel" should "follow the shown match, so the match is never under it" in {
    def anchorOf(state: AppState): Option[SurfacePresentation] = state.modalSurface.map(_.presentation)
    val previewed = landed(typed(opened, "needle"), FindSearchPurpose.Preview)
    val settled   = landed(previewed, FindSearchPurpose.Seed)
    val stepped = ModalEventReducer
      .reduce(ModalType.Find, ModalSubmit, ModalEventReducer.reduce(ModalType.Find, ModalSubmit, settled).state)
      .state
    val nothing = landed(typed(stepped, "zzz"), FindSearchPurpose.Preview)

    anchorOf(previewed) shouldBe Some(
      SurfacePresentation.Floating(Some(CursorPosition(60, 8)), SurfacePlacement.BelowCursor)
    )
    anchorOf(settled) shouldBe Some(
      SurfacePresentation.Floating(Some(CursorPosition(60, 8)), SurfacePlacement.BelowCursor)
    )
    anchorOf(stepped) shouldBe Some(
      SurfacePresentation.Floating(Some(CursorPosition(80, 8)), SurfacePlacement.BelowCursor)
    )
    anchorOf(nothing) shouldBe Some(
      SurfacePresentation.Floating(Some(CursorPosition(80, 8)), SurfacePlacement.BelowCursor)
    )
  }

  private def footerOf(find: Modal.Find): List[String] =
    com.serenity.ui.layout.ModalSurfaceComposition
      .forModal(find, com.serenity.ui.layout.LayoutRect(0, 0, 60, 20), 1)
      .getOrElse(fail("no find composition"))
      .paintBoxes
      .flatMap(_.text)

  it should "show a lone match in its footer only, with no result list" in {
    val texts = footerOf(Modal.Find(TextField.of("needle"), Vector(FindResult(60, 8)), 0))

    texts should contain("1 of 1 · 61:9")
    texts should not contain "1. 61:9"
  }

  it should "hold its height as the query settles, with no list of one visible row" in {
    import com.serenity.ui.layout.{LayoutRect, ModalSurfaceComposition}
    val previewing = Modal.Find(TextField.of("needle"), Vector.empty, 0, preview = Some(FindResult(60, 8)))
    val settled    = Modal.Find(TextField.of("needle"), hits, 1)
    val height     = ModalSurfaceComposition.frameHeight(settled, targetRows = 1, width = 72)
    val texts = ModalSurfaceComposition
      .forModal(settled, LayoutRect(0, 0, 72, height), targetRows = 1)
      .getOrElse(fail("no find composition"))
      .paintBoxes
      .flatMap(_.text)

    height shouldBe ModalSurfaceComposition.frameHeight(previewing, targetRows = 1, width = 72)
    texts should contain("2 of 3 · 61:9")
    texts.filter(_.matches("""\d+\. \d+:\d+""")) shouldBe Nil
  }

  it should "count the settled matches as which of how many, and say when there are none" in {
    footerOf(Modal.Find(TextField.of("needle"), hits, 1)) should contain("2 of 3 · 61:9")
    footerOf(Modal.Find(TextField.of("zzz"), Vector.empty, 0)) should contain("No matches")
  }

  "The find surface" should "say it is counting the matches, then where the nearest one is" in {
    val plan = com.serenity.ui.layout.ModalSurfaceComposition
      .forModal(
        Modal.Find(TextField.of("needle"), Vector.empty, 0, preview = Some(FindResult(60, 8))),
        com.serenity.ui.layout.LayoutRect(0, 0, 60, 20),
        1
      )
      .getOrElse(fail("no find composition"))

    plan.paintBoxes.flatMap(_.text) should contain("Counting… · 61:9")
    plan.paintBoxes.flatMap(_.text) should not contain "0 matches"
  }

/** The two searches against a clock the spec moves: the preview a debounce after a key, every match only once typing
  * pauses.
  */
class FindAsYouTypeTimingSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private def activeFindModal(state: AppState): Option[Modal.Find] =
    state.modalSurface.flatMap(_.content match
      case SurfaceContent.ModalWorkflow(find: Modal.Find) => Some(find)
      case _                                              => None)

  /** An editor holding "one needle / two / three needle", the caret at the top, find open. */
  private def started(clock: ManualDelayClock, config: AppConfig, ahead: WrapAhead = WrapAhead.none): IO[StateManager] =
    for
      editor <- acquire(
        StateManager(
          testLogger("FindAsYouTypeSpec"),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor,
          delayClock = clock,
          wrapAhead = _ => ahead
        )
      )
      _ <- AppStartup.initializeState(
        editor,
        editor.sessionStartupInfo,
        com.serenity.ui.theme.Theme.default,
        ViewportSize(80, 24),
        appConfig = config
      )
      _ <- editor.applyEvent(Enter)
      _ <- "one needle\ntwo\nthree needle".toList.traverse_(char =>
        editor.applyEvent(if char == '\n' then Enter else InsertChar(char))
      )
      _ <- editor.applyEvent(MoveToStartOfFile)
      _ <- editor.applyEvent(OpenFind)
    yield editor

  "A find preview" should "have the page it shows laid out before the view goes there" in {
    val laidOut = new java.util.concurrent.atomic.AtomicReference(Vector.empty[AppState])
    val recording = new WrapAhead:
      def after(state: AppState): Unit            = ()
      override def layOut(target: AppState): Unit = laidOut.updateAndGet(_ :+ target): Unit
    val previewed = (for
      clock  <- ManualDelayClock.create
      editor <- started(clock, AppConfig.conventional, recording)
      _      <- "three".toList.traverse_(char => editor.applyEvent(ModalInsertChar(char)))
      _      <- clock.advance(60.millis)
      shown <- AwaitCondition.awaitValue(editor.getCurrentState)(state =>
        activeFindModal(state).exists(_.preview.isDefined)
      )
      // The settle search waits on this clock too, so it is let run before the effects are awaited.
      _     <- clock.advance(300.millis)
      _     <- editor.runtimeLifecycle.awaitEffects
      state <- editor.getCurrentState
    yield state).timeout(30.seconds).unsafeRunSync()

    val match_ = ModalEventReducer.shownFindMatch(previewed)
    val viewOf = (state: AppState) => state.activeBuffer.map(_.viewport)
    laidOut.get.filter(target => ModalEventReducer.shownFindMatch(target) == match_).map(viewOf) should contain(
      viewOf(previewed)
    )
  }

  "The find searches" should "wait out the configured settle delay before looking for every match" in {
    val (early, settled) = (for
      clock  <- ManualDelayClock.create
      editor <- started(clock, AppConfig.conventional.withFindSettleDelayMillis(1000L))
      _      <- "nee".toList.traverse_(char => editor.applyEvent(ModalInsertChar(char)))
      _      <- clock.advance(400.millis)
      _ <- AwaitCondition.awaitValue(editor.getCurrentState)(state =>
        activeFindModal(state).exists(_.preview.isDefined)
      )
      early <- editor.getCurrentState
      _     <- clock.advance(700.millis)
      settled <- AwaitCondition.awaitValue(editor.getCurrentState)(state =>
        activeFindModal(state).exists(_.results.size == 2)
      )
    yield (early, settled)).timeout(30.seconds).unsafeRunSync()

    activeFindModal(early).map(_.results) shouldBe Some(Vector.empty)
    activeFindModal(settled).map(_.results.size) shouldBe Some(2)
  }

  it should "preview the nearest match one debounce after a key, and settle only once typing pauses" in {
    val (previewed, stillTyping, settled) = (for
      clock  <- ManualDelayClock.create
      editor <- started(clock, AppConfig.conventional)
      _      <- "nee".toList.traverse_(char => editor.applyEvent(ModalInsertChar(char)) >> clock.advance(60.millis))
      previewed <- AwaitCondition.awaitValue(editor.getCurrentState)(state =>
        activeFindModal(state).exists(_.preview.isDefined)
      )
      stillTyping = activeFindModal(previewed).map(_.results)
      _ <- clock.advance(300.millis)
      settled <- AwaitCondition.awaitValue(editor.getCurrentState)(state =>
        activeFindModal(state).exists(_.results.size == 2)
      )
    yield (previewed, stillTyping, settled)).timeout(30.seconds).unsafeRunSync()

    stillTyping shouldBe Some(Vector.empty)
    activeFindModal(settled).map(_.preview) shouldBe Some(None)
    settled.persisted.buffers.values.flatMap(_.editing.cursorPositions.headOption) should contain(CursorPosition(0, 0))
  }
