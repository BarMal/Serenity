package com.serenity.state.manager

import cats.Monoid
import com.serenity.state.models.*
import com.serenity.ui.layout.WindowTitle

/** The damage of the chrome rows that are derived from the state each frame rather than stored as surfaces, so the
  * generic surface-list comparison never sees them change: the floating status row, the tab strip and the in-app menu
  * bar.
  */
private[manager] object DerivedSurfaceDamage:

  def between(before: AppState, after: AppState): Damage =
    Monoid[Damage].combineAll(List(statusLine(before, after), tabBar(before, after), menuBar(before, after)))

  /** The floating status row is a *derived* surface (`AppState.floatingStatusLineSurface`), synthesized per frame
    * rather than stored in `runtime.uiSurfaces`, so the generic surface-list comparison never sees it change.
    */
  private def statusLine(before: AppState, after: AppState): Damage =
    if before.floatingStatusLineSurface == after.floatingStatusLineSurface then Damage.Nothing
    else Damage.Surface(UiSurface.StatusLineSurfaceId)

  /** The tab strip is derived too (`AppState.tabBarSurface`), and shows each buffer's title and dirty glyph -- the same
    * facts a pane header shows, so it changes on the keystroke that raises [[Damage.PaneChrome]]. A strip shown on both
    * sides stays inside its own rect, so its change is scoped to the strip. The tab under the pointer is not part of
    * the strip's content, but it decides which inactive tab shows its close box, so a change of it damages the strip
    * too. Only a strip shown on both sides is compared: one appearing or going away is left to whatever reported it
    * before.
    */
  private def tabBar(before: AppState, after: AppState): Damage =
    val hoverChanged = before.runtime.pointerGesture.hoveredTab != after.runtime.pointerGesture.hoveredTab
    (before.tabBarSurface, after.tabBarSurface) match
      case (Some(beforeStrip), Some(afterStrip)) if beforeStrip != afterStrip || hoverChanged =>
        Damage.Surface(UiSurface.TabBarSurfaceId)
      case _ => Damage.Nothing

  /** The top row showing or going reshapes the chrome below it, so the whole frame is damaged. The row is there while
    * the menu bar shows or the title bar is drawn; one there on both sides whose menus, title or controls changed is
    * damaged within its own row. The open menu's dropdown is a surface of its own and reports its own damage.
    */
  private def menuBar(before: AppState, after: AppState): Damage =
    val (was, now)       = (before.runtime.menuBar, after.runtime.menuBar)
    val (wasRow, nowRow) = (rowShown(before), rowShown(after))
    if wasRow != nowRow then Damage.Everything
    else if nowRow && (was.shown != now.shown || was.titles != now.titles || was.open != now.open ||
          was.underlinedLetters(before.persisted.config) != now.underlinedLetters(after.persisted.config) ||
          titleBarChanged(before, after))
    then Damage.Surface(UiSurface.MenuBarSurfaceId)
    else Damage.Nothing

  private def rowShown(state: AppState): Boolean = state.runtime.menuBar.shown || state.runtime.titleBar.drawn

  private def titleBarChanged(before: AppState, after: AppState): Boolean =
    after.runtime.titleBar.drawn && (before.runtime.titleBar != after.runtime.titleBar ||
      WindowTitle.from(before) != WindowTitle.from(after))
