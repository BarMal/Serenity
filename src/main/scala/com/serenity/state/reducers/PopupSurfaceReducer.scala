package com.serenity.state.reducers

import com.serenity.command.ThemeCommands
import com.serenity.state.models.*
import com.serenity.ui.layout.ListPickerComposition
import com.serenity.ui.theme.config.ThemeCreatorState
import com.serenity.ui.theme.{ListedTheme, ThemeTone}
import com.serenity.ui.widget.Loadable

/** Floating popups opened below the cursor by commands: the theme picker and the theme creator. */
object PopupSurfaceReducer:

  /** A filterable list of `themes`, the light ones above the dark, that previews each theme as it is highlighted,
    * opened on the current theme and restoring it on Escape. `None` when there are no themes: the list is read from
    * disk once at startup and only re-read on demand, so a chooser opened empty would wait on a listing nobody asked
    * for.
    */
  def openThemePicker(themes: List[ListedTheme], state: AppState): Option[ReducerResult] =
    Option.when(themes.nonEmpty) {
      val inSections = themes.sortBy(sectionOrder)
      val current    = state.persisted.theme.name
      val chooser = ListPicker.filterable(
        "Theme",
        inSections.map(themeChoice(_, current)),
        onDismiss = Some(ThemeCommands.applyTheme(current))
      )
      ModalStateReducer.show(Modal.ListPicker(highlighting(chooser, inSections.indexWhere(_.name == current))), state)
    }

  private def themeChoice(theme: ListedTheme, current: String): ListChoice =
    val apply = ThemeCommands.applyTheme(theme.name)
    ListChoice(
      theme.name,
      Option.when(theme.name == current)("current"),
      apply,
      preview = Some(apply),
      section = Some(theme.tone.fold("Other")(_.toString))
    )

  /** Light, then dark, then those whose file could not be read; the sort is stable, so each keeps its own order. */
  private def sectionOrder(theme: ListedTheme): Int = theme.tone.fold(ThemeTone.values.length)(_.ordinal)

  private def highlighting(picker: ListPicker, index: Int): ListPicker =
    picker.items match
      case Loadable.Ready(choices) if index >= 0 =>
        picker.copy(items = Loadable.Ready(choices.select(index, ListPickerComposition.VisibleRows)))
      case _ => picker

  def openThemeCreator(state: AppState): ReducerResult =
    val (stateWithId, surfaceId) = state.allocateSurfaceId
    val withoutCreator = stateWithId.runtime.uiSurfaces.filterNot {
      _.content match
        case SurfaceContent.ThemeCreator(_) => true
        case _                              => false
    }
    val creatorContent = SurfaceContent.ThemeCreator(ThemeCreatorState.fromTheme(state.persisted.theme))
    val creator        = belowCursor(surfaceId, creatorContent, state)
    ReducerResult.noEffects(
      stateWithId
        .copy(runtime = stateWithId.runtime.copy(uiSurfaces = withoutCreator :+ creator))
        .pushFocus(Focus.Surface(surfaceId))
    )

  private def belowCursor(surfaceId: SurfaceId, content: SurfaceContent, state: AppState): UiSurface =
    UiSurface(
      id = surfaceId,
      content = content,
      presentation = SurfacePresentation.Floating(state.activeCursorPosition, SurfacePlacement.BelowCursor)
    )
