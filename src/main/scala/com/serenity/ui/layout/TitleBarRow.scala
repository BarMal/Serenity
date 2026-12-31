package com.serenity.ui.layout

import com.serenity.state.models.AppState

/** What a drawn title bar's row shows for `state`. A window draws its own title bar only where its controls go on the
  * right: SDL keeps macOS's own (`SdlMenuBar`), so the order is the one every other OS uses.
  */
object TitleBarRow:

  private val Controls = WindowControlLayout(WindowControlPlacement.Right, WindowControlLayout.WindowsOrder)

  def of(state: AppState, letters: List[Option[Int]]): TitleBarSurfaceComposition.Row =
    val bar = state.runtime.menuBar
    TitleBarSurfaceComposition.Row(
      menuTitles = if bar.shown then bar.titles else Nil,
      openMenu = bar.open,
      letters = letters,
      title = WindowTitle.from(state),
      controls = Controls,
      maximized = state.runtime.titleBar.maximized,
      hovered = state.runtime.titleBar.hovered
    )
