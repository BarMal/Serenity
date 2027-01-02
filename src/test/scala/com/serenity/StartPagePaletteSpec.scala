package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfigOps.*
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Focus, SurfaceContent, SurfaceId}
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.{
  CommandRunnerSurfaceComposition,
  LayoutRect,
  SceneNodeId,
  SurfaceFrameLayout,
  SurfacePaintBox,
  UiSceneSnapshot,
  ViewportSize
}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** With no caret to open below -- on the start page, or once the last document has closed -- Settings (File > Settings)
  * is centred across the window with its top a fifth of the way down, rather than taking the keyboard while drawn
  * nowhere.
  */
class StartPagePaletteSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val viewport = ViewportSize(120, 60)

  private def onStartPage(): UiScenarioDriver =
    val d = acquire(UiScenarioDriver.create("start-page-palette", UiScenarioEnvironment(viewport = viewport)))
      .unsafeRunSync()
    (d.dispatch(RunCommand("return-to-start-page")) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    val state = d.state.unsafeRunSync()
    withClue("the real start page, with no editor behind it: ") {
      state.startPageSurface.isDefined shouldBe true
      state.persisted.layout.activeEditorPaneId shouldBe None
    }
    d

  private def focusedSurface(state: AppState): SurfaceId =
    state.persisted.focus match
      case Focus.Surface(id) => id
      case other             => fail(s"expected a surface to have the keyboard, got $other")

  /** The rect of the surface holding the keyboard, as laid out and drawn. */
  private def drawnFocusedRect(d: UiScenarioDriver, name: String): LayoutRect =
    val frame   = d.renderFrame(name).unsafeRunSync()
    val focused = focusedSurface(d.state.unsafeRunSync())
    frame.evidence.surfaceRects.getOrElse(focused, fail(s"$focused has the keyboard but was not laid out"))

  private def centredAFifthDown(rect: LayoutRect): Unit =
    withClue(s"$rect in $viewport: ") {
      rect.y shouldBe viewport.height / 5
      (rect.x - (viewport.width - rect.x - rect.width)).abs should be <= 1
    }

  /** The item boxes and the key-hint box of the composition the renderer paints for the open command surface. */
  private def itemsAndKeyHint(state: AppState): (List[SurfacePaintBox], SurfacePaintBox) =
    val surface  = state.commandRunnerSurface.getOrElse(fail("expected a command surface"))
    val viewport = state.runtime.viewportSize.getOrElse(fail("expected a viewport size"))
    val runner = surface.content match
      case SurfaceContent.CommandPalette(runner) => runner
      case other                                 => fail(s"expected a command palette, got $other")
    val frame = UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(surface.id))
      .getOrElse(fail("expected the command surface's scene node"))
      .frameRect
    val config = state.persisted.config
    val boxes = CommandRunnerSurfaceComposition
      .forRunner(
        runner,
        frame,
        config.effectiveCommandRunnerItemGapRows,
        SurfaceFrameLayout.itemTargetRowsFor(surface.content, state),
        showKeyHints = config.surfaceConfig.commandRunnerShowKeyHints,
        headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
      )
      .paintBoxes
    val hint = boxes
      .find(_.text.exists(_.contains("Esc close")))
      .getOrElse(fail(s"expected a key-hint row among ${boxes.flatMap(_.text)}"))
    (boxes.filter(_.focusId.isDefined), hint)

  "Settings opened from the start page" should "be laid out and drawn, centred a fifth of the way down" in {
    val d = onStartPage()
    d.dispatch(RunCommand("open-settings")).unsafeRunSync()

    centredAFifthDown(drawnFocusedRect(d, "start-page-settings"))
  }

  /** The state the last document's close leaves behind: no start page, and a pane with nothing in it to hold a caret.
    */
  private def withLastDocumentClosed(): UiScenarioDriver =
    val d = acquire(UiScenarioDriver.create("start-page-palette", UiScenarioEnvironment(viewport = viewport)))
      .unsafeRunSync()
    (d.dispatch(RunCommand("close")) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    val state = d.state.unsafeRunSync()
    withClue("no start page and no caret: ") {
      state.startPageSurface shouldBe None
      state.activeBuffer shouldBe None
    }
    d

  it should "give the keyboard back to the start page on Esc" in {
    val d         = onStartPage()
    val startPage = d.state.unsafeRunSync().startPageSurface.map(_.id).getOrElse(fail("expected the start page"))
    d.dispatch(RunCommand("open-settings")).unsafeRunSync()
    d.dispatch(Escape).unsafeRunSync()

    d.state.unsafeRunSync().persisted.focus shouldBe Focus.Surface(startPage)
  }

  it should "keep its top and fit whole rows into a short window" in {
    val short = ViewportSize(120, 24)
    val d = acquire(UiScenarioDriver.create("start-page-palette", UiScenarioEnvironment(viewport = short)))
      .unsafeRunSync()
    (d.dispatch(RunCommand("return-to-start-page")) >> d.stateManager.runtimeLifecycle.awaitEffects).unsafeRunSync()
    d.dispatch(RunCommand("open-settings")).unsafeRunSync()

    val rect = drawnFocusedRect(d, "start-page-settings-short")
    withClue(s"$rect in $short: ") {
      rect.y shouldBe short.height / 5
      rect.y + rect.height should be <= short.height
    }
    val (items, hint) = itemsAndKeyHint(d.state.unsafeRunSync())
    hint.rect.y - (items.last.rect.y + items.last.rect.height) shouldBe 0.5
  }

  "Settings opened after the last document closed" should "be placed by the same rule" in {
    val d = withLastDocumentClosed()
    d.dispatch(RunCommand("open-settings")).unsafeRunSync()

    centredAFifthDown(drawnFocusedRect(d, "closed-settings"))
  }

  it should "let go of the keyboard on Esc" in {
    val d      = withLastDocumentClosed()
    val before = d.state.unsafeRunSync().persisted.focus
    d.dispatch(RunCommand("open-settings")).unsafeRunSync()
    d.dispatch(Escape).unsafeRunSync()

    d.state.unsafeRunSync().persisted.focus shouldBe before
  }

  /** What the menu and keys can open with no caret, each of which takes the keyboard as it opens. */
  private val keyboardTakers = List(
    "theme-chooser",
    "theme-creator",
    "goto-line",
    "find",
    "replace",
    "paste-from-history",
    "open-session",
    "save-session-as",
    "recover-discarded-text",
    "go-to-file",
    "file-search",
    "arrange-panels"
  )

  "Any surface that takes the keyboard with no caret" should "be laid out, from the start page or an emptied pane" in {
    val unplaced = for
      (where, open) <- List[(String, () => UiScenarioDriver)](
        "start page"   -> (() => onStartPage()),
        "emptied pane" -> (() => withLastDocumentClosed())
      )
      command <- keyboardTakers
      d = open()
      _ = d.dispatch(RunCommand(command)).unsafeRunSync()
      focused <- d.state.unsafeRunSync().persisted.focus match
        case Focus.Surface(id) => Some(id)
        case _                 => None
      if !d.renderFrame(s"$command-no-caret").unsafeRunSync().evidence.surfaceRects.contains(focused)
    yield s"$command from the $where"

    unplaced shouldBe Nil
  }

  "Find, Replace and Go to Line with no caret" should "keep to the dialogs' 72 columns, centred" in {
    val tooWide = for
      command <- List("find", "replace", "goto-line")
      d    = onStartPage()
      _    = d.dispatch(RunCommand(command)).unsafeRunSync()
      rect = drawnFocusedRect(d, s"$command-no-caret-width")
      if rect.width > 72 || (rect.x - (viewport.width - rect.x - rect.width)).abs > 1
    yield s"$command: $rect"

    tooWide shouldBe Nil
  }

  "Ctrl+P on the start page" should "open the palette, laid out and drawn by the same rule" in {
    val d = onStartPage()
    d.dispatch(ToggleCommandRunner).unsafeRunSync()

    val state = d.state.unsafeRunSync()
    state.commandPickerSurface.map(_.id) shouldBe Some(focusedSurface(state))
    centredAFifthDown(drawnFocusedRect(d, "start-page-palette"))
  }

  it should "give the keyboard back to the start page on Esc" in {
    val d         = onStartPage()
    val startPage = d.state.unsafeRunSync().startPageSurface.map(_.id).getOrElse(fail("expected the start page"))
    d.dispatch(ToggleCommandRunner).unsafeRunSync()
    d.dispatch(Escape).unsafeRunSync()

    val state = d.state.unsafeRunSync()
    state.commandPickerSurface shouldBe None
    state.persisted.focus shouldBe Focus.Surface(startPage)
  }
