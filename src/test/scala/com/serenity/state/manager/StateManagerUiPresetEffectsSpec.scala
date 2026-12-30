package com.serenity.state.manager

import java.nio.file.Path

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import com.serenity.command.{CommandRunner, SettingsPage, SettingsSurfaceState, UiPresetsIntent}
import com.serenity.config.{AppConfig, PreferredWindowSize}
import com.serenity.rope.Balance
import com.serenity.session.{SessionManager, SessionPersistence, SessionSaveTrigger}
import com.serenity.state.models.*
import com.serenity.ui.fonts.FontLoader.TextScaleMode
import com.serenity.ui.fonts.{FontFamilyCatalog, FontLoader}
import com.serenity.ui.layout.PanelPosition
import com.serenity.ui.presets.{UiPreset, UiPresetStore}
import com.serenity.ui.theme.Theme
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Exercises [[StateManagerUiPresetEffects]] on its own: a real [[UiPresetStore]] backed by a temp file, a
  * session-persistence double that records triggers instead of writing, and plain closures for the remaining
  * collaborators, so each [[UiPresetsIntent]] case can be checked for the state it lands, the preset store it writes,
  * and the collaborators it fires -- rather than through a fully composed `StateManager`.
  */
class StateManagerUiPresetEffectsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  final private class RecordingSessionPersistence(triggers: Ref[IO, List[SessionSaveTrigger]], root: Path)
      extends SessionPersistence(
        SessionManager.create(root, AppThemeManager.create, NoOpLogger.impl[IO], SessionManager.SessionPolicy()),
        SessionManager.SessionPolicy()
      ):
    override def maybeSaveSession(appState: AppState, trigger: SessionSaveTrigger): IO[Unit] =
      triggers.update(_ :+ trigger)

  final private class Harness(
      val stateRef: Ref[IO, AppState],
      val store: UiPresetStore,
      val sessionTriggers: Ref[IO, List[SessionSaveTrigger]],
      val fontConfigs: Ref[IO, List[FontLoader.FontConfig]],
      val persistedConfigs: Ref[IO, List[AppConfig]],
      val markdownPreviewOpens: Ref[IO, Int],
      val fullScreenRequests: Ref[IO, List[FullScreenRequest]],
      val presets: StateManagerUiPresetEffects
  ):
    def currentState: AppState = stateRef.get.unsafeRunSync()

    def currentRunner: CommandRunner =
      currentState.commandRunnerSurface
        .map(_.content)
        .collectFirst {
          case SurfaceContent.CommandPalette(runner) =>
            runner
        }
        .getOrElse(fail("Expected a CommandPalette surface to be present"))

  private def leftExplorerAwaiting(state: AppState): Set[Path] =
    state.pinnedSurfaces
      .filter(surface =>
        state.persisted.layout.workspaceTree.flatMap(_.positionForSurface(surface.id)).contains(PanelPosition.Left)
      )
      .map(_.content)
      .collect { case SurfaceContent.DirectoryTree(tree, _, _) => tree.awaitingListing }
      .flatten
      .toSet

  private def harness(
    initialState: AppState = AppState.initial,
    windowSize: Option[PreferredWindowSize] = None,
    fullScreen: Boolean = false
  ): Harness =
    val root      = TestTemp.directory("ui-preset-effects-spec")
    val store     = UiPresetStore(root.resolve("ui-presets.json"))
    val stateRef  = Ref.of[IO, AppState](initialState).unsafeRunSync()
    val triggers  = Ref.of[IO, List[SessionSaveTrigger]](Nil).unsafeRunSync()
    val fonts     = Ref.of[IO, List[FontLoader.FontConfig]](Nil).unsafeRunSync()
    val persisted = Ref.of[IO, List[AppConfig]](Nil).unsafeRunSync()
    val previews  = Ref.of[IO, Int](0).unsafeRunSync()
    val requests  = Ref.of[IO, List[FullScreenRequest]](Nil).unsafeRunSync()

    new Harness(
      stateRef,
      store,
      triggers,
      fonts,
      persisted,
      previews,
      requests,
      new StateManagerUiPresetEffects(
        stateRef.get,
        NoOpLogger.impl[IO],
        store,
        PresetScreen(IO.pure(windowSize), IO.pure(fullScreen), request => requests.update(_ :+ request)),
        AppThemeManager.create,
        fontConfig => fonts.update(_ :+ fontConfig),
        new RecordingSessionPersistence(triggers, root),
        config => persisted.update(_ :+ config),
        (state, _) => state,
        previews.update(_ + 1),
        transition => stateRef.update(state => AppStateValidation.validated(transition(state)).getOrElse(state)),
        inlineLanes(stateRef)
      )
    )

  /** Runs lane jobs and applies their results in place, so each case can be asserted as soon as it returns. */
  private def inlineLanes(stateRef: Ref[IO, AppState]): EffectLanePort =
    new EffectLanePort:
      def submitEffect(lane: com.serenity.state.effects.Lane.Keyed, job: IO[Unit]): IO[Unit] = job
      def dispatchEffectResult(result: EffectResult, onApplied: AppState => IO[Unit]): IO[Unit] =
        stateRef.get.flatMap { current =>
          val next = EffectResult.applyIfCurrent(current, result)
          if next eq current then IO.unit else stateRef.set(next) >> onApplied(next)
        }

  /** A live workspace with an open `CommandPalette` surface -- the surface every "context" side effect
    * (`editingPresetName`, `statusMessage`, drilled settings group, focus) is written onto.
    */
  private def commandPaletteState(base: AppState = AppState.initial): AppState =
    val surface =
      UiSurface(
        SurfaceId("palette"),
        SurfaceContent.CommandPalette(CommandRunner.empty),
        SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
      )
    base.copy(runtime = base.runtime.copy(uiSurfaces = base.runtime.uiSurfaces :+ surface))

  "StateManagerUiPresetEffects" should "ignore SaveUiPresetAsNew with a blank name" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.SaveUiPresetAsNew("   ")).unsafeRunSync()

    fixture.store.list().unsafeRunSync() shouldBe Nil
    fixture.currentRunner.statusMessage shouldBe None
  }

  it should "save the live workspace as a new preset and focus its editing group" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.SaveUiPresetAsNew("My Layout")).unsafeRunSync()

    fixture.store.list().unsafeRunSync().map(_.name) shouldBe List("My Layout")

    val after  = fixture.currentState
    val runner = fixture.currentRunner
    runner.editingPresetName shouldBe Some("My Layout")
    runner.statusMessage shouldBe Some("Preset saved. Configure My Layout.")
    runner.editingItemId shouldBe None
    runner.activeSettingsSurface shouldBe Some(
      SettingsSurfaceState(
        SettingsPage.Group("settings-preset-edit"),
        List(SettingsPage.Group("settings-ui-presets", 2))
      )
    )
    after.persisted.focus shouldBe Focus.Surface(after.commandRunnerSurface.get.id)
  }

  it should "report a failure rather than creating a preset whose name already exists" in {
    val fixture = harness(commandPaletteState())
    fixture.store.create(UiPreset.capture("Existing", AppState.initial, None)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.SaveUiPresetAsNew("Existing")).unsafeRunSync()

    fixture.store.list().unsafeRunSync().size shouldBe 1
    fixture.currentRunner.statusMessage.get should include("Could not save Existing")
  }

  it should "refuse to overwrite a built-in preset" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.OverwriteUiPreset("Writing")).unsafeRunSync()

    fixture.store.list().unsafeRunSync() shouldBe Nil
    fixture.currentRunner.statusMessage shouldBe Some("Built-in preset cannot be overwritten. Duplicate Writing first.")
    fixture.currentRunner.editingPresetName shouldBe Some("Writing")
  }

  it should "report a missing custom preset on overwrite instead of creating one" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.OverwriteUiPreset("Ghost")).unsafeRunSync()

    fixture.store.list().unsafeRunSync() shouldBe Nil
    fixture.currentRunner.statusMessage shouldBe Some("Custom preset 'Ghost' was not found. Use Save As New Preset.")
  }

  it should "overwrite an existing custom preset with the live workspace" in {
    val liveState =
      commandPaletteState(AppState.initial.copy(persisted = AppState.initial.persisted.copy(theme = Theme.light)))
    val fixture = harness(liveState)
    fixture.store.create(UiPreset.capture("Custom", AppState.initial, None)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.OverwriteUiPreset("Custom")).unsafeRunSync()

    fixture.store.find("Custom").unsafeRunSync().map(_.themeName) shouldBe Some(Some("light"))
    fixture.currentRunner.statusMessage shouldBe Some("Preset overwritten. Configure Custom.")
  }

  it should "leave state untouched when applying a preset that does not exist" in {
    val initial = commandPaletteState()
    val fixture = harness(initial)

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Ghost")).unsafeRunSync()

    fixture.currentState shouldBe initial
    fixture.persistedConfigs.get.unsafeRunSync() shouldBe Nil
  }

  it should "apply a custom preset's theme, config, and font, and auto-save the session" in {
    val fixture = harness(commandPaletteState())
    val preset  = UiPreset(name = "Custom", config = AppConfig.default, themeName = Some(Theme.light.name))
    fixture.store.create(preset).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Custom")).unsafeRunSync()

    val after = fixture.currentState
    after.persisted.theme.name shouldBe "light"
    fixture.persistedConfigs.get.unsafeRunSync().size shouldBe 1
    fixture.fontConfigs.get.unsafeRunSync() shouldBe List(after.persisted.config.editorConfig.fontConfig)
    fixture.sessionTriggers.get.unsafeRunSync() shouldBe List(SessionSaveTrigger.Manual)
    fixture.markdownPreviewOpens.get.unsafeRunSync() shouldBe 0
  }

  it should "apply a built-in workflow preset and leave its pinned directory panels awaiting a listing" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Code")).unsafeRunSync()

    val after = fixture.currentState
    after.persisted.theme.name shouldBe "harbour-dark"
    after.pinnedSurfaces.exists(surface =>
      after.persisted.layout.workspaceTree.flatMap(_.positionForSurface(surface.id)).contains(PanelPosition.Left)
    ) shouldBe true
    // The commit boundary lists every directory a docked explorer is waiting on.
    leftExplorerAwaiting(after) shouldBe Set(Path.of("."))
  }

  /** All of `changes`' keys, `fixture.currentRunner`'s trailing "Apply Selected Changes" default selection --
    * confirming with this set is "apply everything", the review's own default before anything is toggled off.
    */
  private def reviewChangeKeys(fixture: Harness): List[String] =
    fixture.currentRunner.surface match
      case review: com.serenity.command.CommandRunnerSurface.PresetDiffReview => review.changes.map(_.key)
      case other => fail(s"Expected a PresetDiffReview surface, got $other")

  it should "open the preset diff review rather than applying immediately, on ReviewUiPreset" in {
    val fixture = harness(commandPaletteState())
    val preset  = UiPreset(name = "Custom", config = AppConfig.default, themeName = Some(Theme.light.name))
    fixture.store.create(preset).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ReviewUiPreset("Custom")).unsafeRunSync()

    fixture.currentRunner.surface shouldBe a[com.serenity.command.CommandRunnerSurface.PresetDiffReview]
    fixture.currentState.persisted.theme.name should not be "light"
    fixture.persistedConfigs.get.unsafeRunSync() shouldBe Nil
  }

  it should "apply a custom preset's theme, config, and font, and auto-save the session, on confirm" in {
    val fixture = harness(commandPaletteState())
    val preset  = UiPreset(name = "Custom", config = AppConfig.default, themeName = Some(Theme.light.name))
    fixture.store.create(preset).unsafeRunSync()
    fixture.presets.interpret(UiPresetsIntent.ReviewUiPreset("Custom")).unsafeRunSync()

    fixture.presets
      .interpret(UiPresetsIntent.ConfirmUiPresetDiffApply("Custom", reviewChangeKeys(fixture)))
      .unsafeRunSync()

    val after = fixture.currentState
    after.persisted.theme.name shouldBe "light"
    fixture.persistedConfigs.get.unsafeRunSync().size shouldBe 1
    fixture.fontConfigs.get.unsafeRunSync() shouldBe List(after.persisted.config.editorConfig.fontConfig)
    fixture.sessionTriggers.get.unsafeRunSync() shouldBe List(SessionSaveTrigger.Manual)
    fixture.markdownPreviewOpens.get.unsafeRunSync() shouldBe 0
  }

  it should "apply a built-in workflow preset and leave its pinned directory panels awaiting a listing, on confirm" in {
    val fixture = harness(commandPaletteState())
    fixture.presets.interpret(UiPresetsIntent.ReviewUiPreset("Code")).unsafeRunSync()

    fixture.presets
      .interpret(UiPresetsIntent.ConfirmUiPresetDiffApply("Code", reviewChangeKeys(fixture)))
      .unsafeRunSync()

    val after = fixture.currentState
    after.persisted.theme.name shouldBe "harbour-dark"
    after.pinnedSurfaces.exists(surface =>
      after.persisted.layout.workspaceTree.flatMap(_.positionForSurface(surface.id)).contains(PanelPosition.Left)
    ) shouldBe true
    // The commit boundary lists every directory a docked explorer is waiting on.
    leftExplorerAwaiting(after) shouldBe Set(Path.of("."))
  }

  private def runningWith(fonts: FontLoader.FontConfig = FontLoader.FontConfig()): AppState =
    val base = commandPaletteState()
    base.copy(persisted = base.persisted.copy(config = base.persisted.config.withFontConfig(fonts.resolvedTextScale)))

  /** What a build before #2389 saved on a 2x screen: the screen's scale in an automatic multiplier. */
  private val autoSavedOnA2xScreen =
    FontLoader.FontConfig(textScaleMode = TextScaleMode.Auto, textScaleMultiplier = 2.0)

  private def fontsOf(fixture: Harness): FontLoader.FontConfig =
    fixture.currentState.persisted.config.editorConfig.fontConfig

  private def savedWith(fonts: FontLoader.FontConfig): UiPreset =
    UiPreset(name = "Custom", config = AppConfig.default.withFontConfig(fonts), themeName = None)

  // The renderer takes the screen's scale, so automatic text adds none, whatever screen a preset was made on (#2389).
  it should "keep automatic text unscaled when a built-in workflow is applied" in {
    val fixture = harness(runningWith())

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Compact")).unsafeRunSync()

    fontsOf(fixture).textScaleMode shouldBe TextScaleMode.Auto
    fontsOf(fixture).textScaleMultiplier shouldBe 1.0
    fixture.fontConfigs.get.unsafeRunSync().lastOption shouldBe Some(fontsOf(fixture))
  }

  it should "draw a preset an earlier build saved on a 2x screen unscaled" in {
    val fixture = harness(runningWith())
    fixture.store.create(savedWith(autoSavedOnA2xScreen)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Custom")).unsafeRunSync()

    fixture.sessionTriggers.get.unsafeRunSync() shouldBe List(SessionSaveTrigger.Manual)
    fontsOf(fixture).textScaleMultiplier shouldBe 1.0
  }

  it should "take the scale a preset fixes by hand" in {
    val fixture = harness(runningWith())
    val fixed   = FontLoader.FontConfig(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 1.5)
    fixture.store.create(savedWith(fixed)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Custom")).unsafeRunSync()

    (fontsOf(fixture).textScaleMode, fontsOf(fixture).textScaleMultiplier) shouldBe (TextScaleMode.Manual, 1.5)
  }

  it should "not offer a screen's scale an earlier build saved as a change in the review" in {
    val fixture = harness(runningWith())
    fixture.store.create(savedWith(autoSavedOnA2xScreen)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ReviewUiPreset("Custom")).unsafeRunSync()

    reviewChangeKeys(fixture) should not contain "typography.scale.factor"
  }

  it should "drop the hand-fixed factor when only the automatic mode is taken from the review" in {
    val fixed   = FontLoader.FontConfig(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 1.5)
    val fixture = harness(runningWith(fixed))
    fixture.store.create(savedWith(FontLoader.FontConfig())).unsafeRunSync()

    fixture.presets
      .interpret(UiPresetsIntent.ConfirmUiPresetDiffApply("Custom", List("typography.scale.mode")))
      .unsafeRunSync()

    (fontsOf(fixture).textScaleMode, fontsOf(fixture).textScaleMultiplier) shouldBe (TextScaleMode.Auto, 1.0)
  }

  it should "reject applying a preset that requires an unavailable font" in {
    val defaults = FontLoader.FontConfig()
    val state    = commandPaletteState()
    // Off Linux the default catalogue cannot list the machine's families, so it holds none missing; name them outright.
    val machineFamilies = FontFamilyCatalog(
      monospace = List(defaults.codeFontFamily),
      text = List(defaults.textFontFamily),
      ui = List(defaults.uiFontFamily)
    )
    val fixture = harness(
      state.copy(runtime =
        state.runtime.copy(capabilities = state.runtime.capabilities.copy(fontFamilies = machineFamilies))
      )
    )
    val fontConfig = defaults.copy(textFontFamily = "Definitely-Not-An-Installed-Font-XYZ")
    val preset = UiPreset(
      name = "Custom",
      config = AppConfig.default.withFontConfig(fontConfig),
      themeName = Some(Theme.dark.name)
    )
    fixture.store.create(preset).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Custom")).unsafeRunSync()

    fixture.currentRunner.statusMessage shouldBe Some(
      "Cannot preview Custom: Preset requires unavailable text font 'Definitely-Not-An-Installed-Font-XYZ'."
    )
    fixture.persistedConfigs.get.unsafeRunSync() shouldBe Nil
  }

  it should "judge a preset's fonts against the families the frontend lists" in {
    val family = "Family-Only-The-Frontend-Lists"
    val state  = commandPaletteState()
    val listing = state.copy(runtime =
      state.runtime.copy(capabilities =
        state.runtime.capabilities.copy(fontFamilies =
          FontFamilyCatalog(monospace = List(FontLoader.BundledCodeFontFamily), text = List(family), ui = List(family))
        )
      )
    )
    val fixture = harness(listing)
    val preset = UiPreset(
      name = "Custom",
      config =
        AppConfig.default.withFontConfig(FontLoader.FontConfig().copy(textFontFamily = family, uiFontFamily = family)),
      themeName = Some(Theme.dark.name)
    )
    fixture.store.create(preset).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Custom")).unsafeRunSync()

    fixture.currentRunner.statusMessage.exists(_.contains("unavailable")) shouldBe false
  }

  it should "reject applying a preset whose theme cannot be loaded" in {
    val fixture = harness(commandPaletteState())
    val preset =
      UiPreset(name = "Custom", config = AppConfig.default, themeName = Some("does-not-exist-theme"))
    fixture.store.create(preset).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Custom")).unsafeRunSync()

    val message = fixture.currentRunner.statusMessage.getOrElse(fail("Expected a status message"))
    message should startWith("Cannot preview Custom: Theme 'does-not-exist-theme' could not be loaded")
    fixture.persistedConfigs.get.unsafeRunSync() shouldBe Nil
  }

  it should "apply a preset that names no theme without loading one, keeping the current theme" in {
    val initial = commandPaletteState(
      AppState.initial.copy(persisted = AppState.initial.persisted.copy(theme = Theme.light))
    )
    val fixture = harness(initial)
    fixture.store.create(UiPreset(name = "Custom", config = AppConfig.default)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Custom")).unsafeRunSync()

    fixture.currentState.persisted.theme.name shouldBe "light"
    fixture.persistedConfigs.get.unsafeRunSync().size shouldBe 1
  }

  it should "report a missing source preset on duplicate instead of creating one" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.DuplicateUiPreset("Ghost", "Copy")).unsafeRunSync()

    fixture.store.list().unsafeRunSync() shouldBe Nil
  }

  it should "duplicate an existing custom preset under a new name" in {
    val fixture = harness(commandPaletteState())
    fixture.store.create(UiPreset.capture("Custom", AppState.initial, None)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.DuplicateUiPreset("Custom", "Custom Copy")).unsafeRunSync()

    fixture.store.list().unsafeRunSync().map(_.name).toSet shouldBe Set("Custom", "Custom Copy")
    fixture.currentRunner.statusMessage shouldBe Some("Preset duplicated. Configure Custom Copy.")
  }

  it should "duplicate a built-in preset into a new custom preset that names no theme, as the built-in names none" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.DuplicateUiPreset("Writing", "My Writing")).unsafeRunSync()

    fixture.store.find("My Writing").unsafeRunSync().map(_.themeName) shouldBe Some(None)
  }

  it should "refuse to rename a built-in preset" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.RenameUiPreset("Writing", "My Writing")).unsafeRunSync()

    fixture.store.list().unsafeRunSync() shouldBe Nil
    fixture.currentRunner.statusMessage shouldBe Some("Built-in preset cannot be renamed. Duplicate Writing first.")
  }

  it should "rename an existing custom preset" in {
    val fixture = harness(commandPaletteState())
    fixture.store.create(UiPreset.capture("Custom", AppState.initial, None)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.RenameUiPreset("Custom", "Renamed")).unsafeRunSync()

    fixture.store.list().unsafeRunSync().map(_.name) shouldBe List("Renamed")
    fixture.currentRunner.statusMessage shouldBe Some("Preset renamed. Configure Renamed.")
  }

  it should "refuse to delete a built-in preset" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.DeleteUiPreset("Writing")).unsafeRunSync()

    fixture.currentRunner.statusMessage shouldBe Some(
      "Built-in preset cannot be deleted. Use Reset Preset to discard overrides."
    )
  }

  it should "delete an existing custom preset and clear the editing context" in {
    val fixture = harness(commandPaletteState())
    fixture.store.create(UiPreset.capture("Custom", AppState.initial, None)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.DeleteUiPreset("Custom")).unsafeRunSync()

    fixture.store.list().unsafeRunSync() shouldBe Nil
    fixture.currentRunner.statusMessage shouldBe Some("Preset deleted.")
    fixture.currentRunner.editingPresetName shouldBe None
  }

  it should "reset a built-in preset, discarding any stored override" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.ResetUiPreset("Writing")).unsafeRunSync()

    fixture.currentRunner.statusMessage shouldBe Some("Preset reset. Configure Writing.")
    fixture.currentRunner.editingPresetName shouldBe Some("Writing")
  }

  it should "warn rather than reset a preset name that is not built-in" in {
    val fixture = harness(commandPaletteState())
    fixture.store.create(UiPreset.capture("Custom", AppState.initial, None)).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ResetUiPreset("Custom")).unsafeRunSync()

    fixture.currentRunner.statusMessage shouldBe None
    fixture.store.list().unsafeRunSync().map(_.name) shouldBe List("Custom")
  }

  it should "put the window into full screen when applying a preset that asks for it" in {
    val fixture = harness(commandPaletteState())
    fixture.store.create(UiPreset(name = "Desk", config = AppConfig.default, fullScreen = Some(true))).unsafeRunSync()

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Desk")).unsafeRunSync()

    fixture.fullScreenRequests.get.unsafeRunSync() shouldBe List(FullScreenRequest.Enter)
  }

  it should "leave the window alone when applying a preset that names no full screen" in {
    val fixture = harness(commandPaletteState())

    fixture.presets.interpret(UiPresetsIntent.ApplyUiPreset("Writing")).unsafeRunSync()

    fixture.fullScreenRequests.get.unsafeRunSync() shouldBe Nil
  }

  it should "record full screen in a preset saved while the window is in full screen" in {
    val fixture = harness(commandPaletteState(), fullScreen = true)

    fixture.presets.interpret(UiPresetsIntent.SaveUiPresetAsNew("Desk")).unsafeRunSync()

    fixture.store.find("Desk").unsafeRunSync().flatMap(_.fullScreen) shouldBe Some(true)
  }
