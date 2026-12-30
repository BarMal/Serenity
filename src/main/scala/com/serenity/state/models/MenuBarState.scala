package com.serenity.state.models

import com.serenity.config.MenuBarMode

/** The menu bar the application draws itself, for a window that has none of its own (#2380). `titles` are its menus'
  * names in order and `open` the index of the one whose menu is open; the highlighted item is the dropdown's own.
  * `menus` are every title's menu, made as the first of them opened, so moving between them shows what was true then.
  */
final case class MenuBarState(
    presence: MenuBarState.Presence = MenuBarState.Presence.Absent,
    titles: List[String] = Nil,
    isRevealed: Boolean = false,
    open: Option[Int] = None,
    menus: Vector[ContextMenu] = Vector.empty
):
  import MenuBarState.Presence

  def shown: Boolean = presence match
    case Presence.Absent => false
    case Presence.Always => true
    case Presence.OnAlt  => isRevealed || open.isDefined

  def revealed: MenuBarState = if presence == Presence.Absent then this else copy(isRevealed = true)

  def opened(title: Int): MenuBarState = if presence == Presence.Absent then this else copy(open = Some(title))

  def withMenus(made: Vector[ContextMenu]): MenuBarState = copy(menus = made)

  def closed: MenuBarState = copy(open = None, menus = Vector.empty)

  /** Closes the open menu and hides a bar that only Alt revealed. */
  def dismissed: MenuBarState = copy(isRevealed = false, open = None, menus = Vector.empty)

object MenuBarState:

  val Off: MenuBarState = MenuBarState()

  enum Presence:
    case Absent, OnAlt, Always

  object Presence:

    /** `drawnInApp` is whether the window leaves the menu bar to the application; one that shows its own, or none, as
      * macOS's does, has none drawn for it.
      */
    def of(mode: MenuBarMode, drawnInApp: Boolean): Presence =
      if !drawnInApp then Absent
      else
        mode match
          case MenuBarMode.Hidden  => Absent
          case MenuBarMode.Alt     => OnAlt
          case MenuBarMode.Visible => Always
