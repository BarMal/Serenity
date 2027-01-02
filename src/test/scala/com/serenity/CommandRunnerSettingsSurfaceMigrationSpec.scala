package com.serenity

import com.serenity.command.*
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.RunnerInsertChar
import com.serenity.state.models.*
import com.serenity.state.reducers.CommandRunnerReducer
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Unit-level contract for the settings-navigation methods on `CommandRunner` built on the `activeSettingsSurface` page
  * stack (issue #1059). These were originally written as a faithfulness check cross-comparing the page stack against
  * the flat `CommandRunnerSubmenuState`/`activeSubmenu` field it replaced; now that `activeSubmenu` and its mirroring
  * machinery are fully removed (production and specs read/write `activeSettingsSurface` exclusively), this spec
  * exercises each mutator's `activeSettingsSurface` outcome directly.
  */
class CommandRunnerSettingsSurfaceMigrationSpec extends AnyFlatSpec with Matchers:

  private val registry = CommandRegistry.default

  // "Show all settings" is on: this spec exercises page-stack navigation across the full settings taxonomy, mode
  // filtering (issue #1297) aside.
  private def opened: CommandRunner =
    CommandRunner.empty.activate(registry, AppConfig.default.withShowAllSettingsRegardlessOfMode(true)).openSettings

  "openSettings" should "leave no active settings-surface stack" in {
    opened.activeSettingsSurface shouldBe None
  }

  "enterSelectedGroup" should "push a single-page stack, with no ancestors, for a top-level group" in {
    val entered = opened.withSelectedItem("settings-editor").enterSelectedGroup

    entered.activeSettingsSurface shouldBe Some(SettingsSurfaceState(SettingsPage.Group("settings-editor")))
  }

  it should "build ancestor pages matching the preferred ancestor path when jumping to a search leaf" in {
    given CommandRegistry = registry
    val searched          = opened.updateSettingsSearch("default document")
    val leafIndex         = searched.visibleItems.indexWhere(_.isInstanceOf[CommandSurfaceItem.SettingSearchItem])
    leafIndex should be >= 0
    val entered = searched.withSelectedVisibleIndex(leafIndex).enterSelectedGroup

    entered.activeSettingsSurface.map(_.current.groupId) shouldBe Some("settings-document-defaults")
    entered.activeSettingsSurface.map(_.ancestors.map(_.groupId)) shouldBe Some(List("settings-editor"))
  }

  "enterSelectedSubmenuGroup" should "push, making the left group (at its current index) the nearest ancestor" in {
    val level1 = opened.withSelectedItem("settings-look").enterSelectedGroup.moveSubmenuSelection(2)

    val level2 = level1.enterSelectedSubmenuGroup

    level2.activeSettingsSurface.map(_.current.groupId) shouldBe Some("settings-interface-layout")
    level2.activeSettingsSurface.map(_.ancestors) shouldBe Some(
      List(SettingsPage.Group("settings-look", 2))
    )
  }

  "exitSubmenuToPreview" should "pop and re-point the parent page at the child just left" in {
    val level2 = opened
      .withSelectedItem("settings-look")
      .enterSelectedGroup
      .moveSubmenuSelection(2)
      .enterSelectedSubmenuGroup

    val back = level2.exitSubmenuToPreview

    back.activeSettingsSurface shouldBe Some(SettingsSurfaceState(SettingsPage.Group("settings-look", 2)))
  }

  it should "close the whole stack when there is no parent to reveal" in {
    val level1 = opened.withSelectedItem("settings-look").enterSelectedGroup

    val back = level1.exitSubmenuToPreview

    back.activeSettingsSurface shouldBe None
  }

  "moveSubmenuSelection" should "advance the current page's index" in {
    val level1 = opened.withSelectedItem("settings-look").enterSelectedGroup

    val moved = level1.moveSubmenuSelection(1)

    moved.activeSettingsSurface shouldBe Some(SettingsSurfaceState(SettingsPage.Group("settings-look", 1)))
  }

  it should "drop an Editing page back to Group, mirroring the old model always exiting edit mode" in {
    val editing = editingElementGap // selectedIndex 0 of 8 items

    val moved = editing.moveSubmenuSelection(1)

    moved.activeSettingsSurface.map(_.current) shouldBe Some(SettingsPage.Group("settings-look-advanced", 1))
  }

  "normalizeSubmenuEditMode" should "leave an Editing page alone while its item is still selected" in {
    val editing = editingElementGap

    editing.normalizeSubmenuEditMode shouldBe editing
  }

  it should "revert to a Group page once the edited item is no longer selected" in {
    val editing = editingElementGap
    // Simulate the underlying item list changing so the edited item ("ui-element-gap") is no longer present -- this
    // isolates normalizeSubmenuEditMode's own reconciliation from moveSubmenuSelection (which already clears edit
    // state itself and so can't be used to set this up).
    val stale = editing.activeSettingsSurface match
      case Some(surface) =>
        editing.withDrilledSettingsSurface(
          surface.copy(current =
            SettingsPage.Editing(groupId = "settings-look-advanced", itemId = "no-such-item", draftText = "")
          )
        )
      case None => fail("expected a drilled settings surface")

    val normalized = stale.normalizeSubmenuEditMode

    normalized.activeSettingsSurface shouldBe Some(
      SettingsSurfaceState(
        SettingsPage.Group("settings-look-advanced", 0),
        List(SettingsPage.Group("settings-look", 4))
      )
    )
  }

  "updateSubmenuSearch" should "reset to a filtered Group page at index 0, dropping any Editing page" in {
    val editing = editingElementGap

    val searched = editing.updateSubmenuSearch("gap")

    searched.activeSettingsSurface shouldBe Some(
      SettingsSurfaceState(
        SettingsPage.Group("settings-look-advanced", 0, "gap"),
        List(SettingsPage.Group("settings-look", 4))
      )
    )
  }

  "adjustSelectedSubmenuOption" should "leave activeSettingsSurface untouched" in {
    val level2 = opened
      .withSelectedItem("settings-look")
      .enterSelectedGroup
      .moveSubmenuSelection(2)
      .enterSelectedSubmenuGroup

    val adjusted = level2.adjustSelectedSubmenuOption(1)

    adjusted.activeSettingsSurface shouldBe level2.activeSettingsSurface
    adjusted.optionSelections should not be level2.optionSelections
  }

  "withSelectedFocusedSubmenuIndex" should "set the current page's index directly, mirroring moveSubmenuSelection" in {
    val level1 = opened.withSelectedItem("settings-look").enterSelectedGroup

    val moved = level1.withSelectedFocusedSubmenuIndex(3)

    moved.activeSettingsSurface shouldBe Some(SettingsSurfaceState(SettingsPage.Group("settings-look", 3)))
  }

  it should "drop an Editing page back to Group" in {
    val editing = editingElementGap

    val moved = editing.withSelectedFocusedSubmenuIndex(2)

    moved.activeSettingsSurface.map(_.current) shouldBe Some(SettingsPage.Group("settings-look-advanced", 2))
  }

  "deactivate" should "clear the settings-surface stack along with everything else" in {
    val active = editingElementGap

    val deactivated = active.deactivate

    deactivated.activeSettingsSurface shouldBe None
  }

  // issue #931: `withActiveCategory` is retired along with category tabs -- there is no successor operation, so
  // this test (switching categories closes the settings-surface stack) has nothing left to exercise.

  "updateSearchTerm" should "close the settings-surface stack" in {
    given CommandRegistry = registry
    val level1            = opened.withSelectedItem("settings-look").enterSelectedGroup

    val searched = level1.updateSearchTerm("foo")

    searched.activeSettingsSurface shouldBe None
  }

  "focusedSubmenuItems" should "read through activeSettingsSurface, unfiltered" in {
    val level1 = opened.withSelectedItem("settings-look").enterSelectedGroup

    level1.focusedSubmenuItems.map(_.id) shouldBe level1.submenuItems("settings-look").map(_.id)
  }

  it should "read through activeSettingsSurface, applying its search filter" in {
    val searched = opened
      .withSelectedItem("settings-look")
      .enterSelectedGroup
      .updateSubmenuSearch("layout")

    searched.focusedSubmenuItems.map(_.id) should contain("settings-interface-layout")
    searched.focusedSubmenuItems.size should be < searched.submenuItems("settings-look").size
  }

  "settingsSurfaceItems" should "read through activeSettingsSurface once inside a group" in {
    val level1 = opened.withSelectedItem("settings-look").enterSelectedGroup

    level1.settingsSurfaceItems.map(_.id) shouldBe level1.submenuItems("settings-look").map(_.id)
  }

  "settingsSurfaceSelectedIndex" should "read through activeSettingsSurface, recovering an Editing page's index by item id" in {
    val editing = editingElementGap

    editing.settingsSurfaceSelectedIndex shouldBe 0
  }

  "settingsSurfaceBreadcrumbLabels" should "read through activeSettingsSurface" in {
    val level2 = opened
      .withSelectedItem("settings-look")
      .enterSelectedGroup
      .moveSubmenuSelection(2)
      .enterSelectedSubmenuGroup

    level2.settingsSurfaceBreadcrumbLabels shouldBe List("Settings", "Look", "Interface Layout")
  }

  "submenuBreadcrumbLabels" should "read through activeSettingsSurface.ancestors, reversed back to root-first" in {
    val level2 = opened
      .withSelectedItem("settings-look")
      .enterSelectedGroup
      .moveSubmenuSelection(2)
      .enterSelectedSubmenuGroup

    level2.submenuBreadcrumbLabels("settings-interface-layout") shouldBe List(
      "Look",
      "Interface Layout"
    )
  }

  "withSubmenuEditingItem" should "begin editing a specific item with the given text" in {
    val level2 = advancedLook

    val editing = level2.withSubmenuEditingItem("ui-element-gap", "1")

    editing.activeSettingsSurface.map(_.current) shouldBe Some(
      SettingsPage.Editing(groupId = "settings-look-advanced", itemId = "ui-element-gap", draftText = "1")
    )
  }

  it should "continue (replace) the edit when called again for the same item" in {
    val started = advancedLook
      .withSubmenuEditingItem("ui-element-gap", "1")

    val continued = started.withSubmenuEditingItem("ui-element-gap", "12")

    continued.activeSettingsSurface.map(_.current) shouldBe Some(
      SettingsPage.Editing(groupId = "settings-look-advanced", itemId = "ui-element-gap", draftText = "12")
    )
  }

  it should "be a no-op with no active submenu" in {
    val runner = opened
    runner.withSubmenuEditingItem("ui-element-gap", "1") shouldBe runner
  }

  "withSubmenuEditingText" should "replace the currently-edited item's draft text" in {
    val editing = editingElementGap

    val updated = editing.withSubmenuEditingText("12")

    updated.activeSettingsSurface.map(_.current) shouldBe Some(
      SettingsPage.Editing(groupId = "settings-look-advanced", itemId = "ui-element-gap", draftText = "12")
    )
  }

  it should "be a no-op when nothing is being edited" in {
    val level2 = advancedLook

    level2.withSubmenuEditingText("x") shouldBe level2
  }

  "beginSubmenuRecording" should "begin an Editing page tagged with a fresh RecordingState" in {
    val level2 = advancedLook

    val recording = level2.beginSubmenuRecording("ui-element-gap")

    recording.activeSettingsSurface.map(_.current) shouldBe Some(
      SettingsPage.Editing(
        groupId = "settings-look-advanced",
        itemId = "ui-element-gap",
        draftText = "",
        recording = Some(RecordingState("ui-element-gap"))
      )
    )
  }

  "withPendingRecordedBinding" should "stash a pending keystroke on the current Editing page's RecordingState" in {
    val level2    = advancedLook
    val recording = level2.beginSubmenuRecording("ui-element-gap")
    val info      = com.serenity.keystroke.KeyStrokeInfo(com.serenity.keystroke.InputKey.Ctrl, None, Set.empty)

    val pending = recording.withPendingRecordedBinding(info, 100L)

    pending.activeSettingsSurface.map(_.current) shouldBe Some(
      SettingsPage.Editing(
        groupId = "settings-look-advanced",
        itemId = "ui-element-gap",
        draftText = "",
        recording = Some(RecordingState("ui-element-gap", pendingRecordedBinding = Some(info -> 100L)))
      )
    )
  }

  "clearSubmenuEditingAndRecording" should "cancel an in-progress edit, reverting to a Group page" in {
    val editing = editingElementGap

    val cancelled = editing.clearSubmenuEditingAndRecording

    cancelled.activeSettingsSurface.map(_.current) shouldBe Some(SettingsPage.Group("settings-look-advanced", 0))
  }

  it should "clear all editing/recording sub-state, reverting to a Group page" in {
    val level2    = advancedLook
    val info      = com.serenity.keystroke.KeyStrokeInfo(com.serenity.keystroke.InputKey.Ctrl, None, Set.empty)
    val recording = level2.beginSubmenuRecording("ui-element-gap").withPendingRecordedBinding(info, 100L)

    val cleared = recording.clearSubmenuEditingAndRecording

    // Recovers the Group page's index by looking up "ui-element-gap" itself (pageSelectedIndex's id-lookup for an
    // Editing page), landing on its own position (0) rather than whatever index was selected before
    // beginSubmenuRecording was called directly on an item -- the page stack has no separate "index before editing"
    // field to fall back to (issue #1059's `SettingsPage.Editing` names its item by id, not position).
    cleared.activeSettingsSurface.map(_.current) shouldBe Some(SettingsPage.Group("settings-look-advanced", 0))
  }

  "deleteSubmenuTextBackward" should "delete one character of an Editing page's draft text" in {
    val editing = editingElementGap.withSubmenuEditingItem("ui-element-gap", "12")

    val deleted = editing.deleteSubmenuTextBackward

    deleted.activeSettingsSurface.map(_.current) shouldBe Some(
      SettingsPage.Editing(groupId = "settings-look-advanced", itemId = "ui-element-gap", draftText = "1")
    )
  }

  it should "delete one character of a Group page's search term" in {
    val searched = advancedLook
      .updateSubmenuSearch("gap")

    val deleted = searched.deleteSubmenuTextBackward

    deleted.activeSettingsSurface.map(_.current) shouldBe Some(
      SettingsPage.Group("settings-look-advanced", 0, "ga")
    )
  }

  it should "be a no-op with no text to delete -- never navigating the stack (issue #1059)" in {
    val level2 = advancedLook

    level2.deleteSubmenuTextBackward shouldBe level2
  }

  it should "be a no-op with no activeSettingsSurface" in {
    val runner = opened
    runner.deleteSubmenuTextBackward shouldBe runner
  }

  /** Look > Advanced > ui-element-gap with "1" typed into it, reached the way a key press reaches it -- the same target
    * `SettingsSurfaceSpec` exercises for its footer/breadcrumb assertions.
    */
  private def editingElementGap: CommandRunner =
    runnerFrom(CommandRunnerReducer.reduce(RunnerInsertChar('1'), stateFor(advancedLook), registry).state)

  private def stateFor(runner: CommandRunner): AppState =
    val surface = UiSurface(
      SurfaceId("command-runner"),
      SurfaceContent.CommandPalette(runner),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    AppState(
      persisted = Persisted(buffers = Map.empty, layout = Layout.empty, focus = Focus.Surface(surface.id)),
      runtime = Runtime(uiSurfaces = List(surface), focusHistory = List(Focus.EditorPane(PaneId(1))))
    )

  private def runnerFrom(state: AppState): CommandRunner =
    state.commandRunnerSurface
      .flatMap {
        _.content match
          case SurfaceContent.CommandPalette(runner) => Some(runner)
          case _                                     => None
      }
      .getOrElse(fail("Expected command runner surface"))

  private def advancedLook: CommandRunner =
    opened
      .withSelectedItem("settings-look")
      .enterSelectedGroup
      .moveSubmenuSelection(4)
      .enterSelectedSubmenuGroup
