package com.serenity.ui.layout

import com.serenity.config.{DockedCornerStyle, InterfaceDensityMetrics}
import com.serenity.state.models.AppState

/** Where the window's chrome sits inside the viewport: the in-app menu bar, the tab strip, the docked panels' area and
  * the status bar. The menu bar is the window's own top row, across its whole width, above a notice that pushes the
  * rest of the chrome down and outside the floating margin.
  *
  * With docked corner style `floating` on a pixel surface the element gap is also left round the whole chrome -- at the
  * window's left, right and top, between the tab strip and the panels, above the status bar and below it -- so every
  * element's corners can round. `flush`, a zero gap or a cell grid leave `inset` at 0, and every rectangle is then
  * today's (#2389).
  */
final case class ChromeFrame(
    inset: Int,
    tabBarHeight: Int,
    gutterHeight: Int,
    viewport: ViewportSize,
    noticeTopRows: Int = 0,
    noticeBottomRows: Int = 0,
    menuBarHeight: Int = 0
):

  private val tabGap    = if tabBarHeight > 0 then inset else 0
  private val gutterGap = if gutterHeight > 0 then inset else 0
  private val top       = menuBarHeight + noticeTopRows + inset + tabBarHeight + tabGap

  /** The row a notice that pushes the chrome down starts on: the first below the menu bar. */
  val noticeTop: Int = menuBarHeight

  val menuBarRect: Option[LayoutRect] =
    Option.when(menuBarHeight > 0)(LayoutRect(0, 0, viewport.width, menuBarHeight))
  private val bottom = noticeBottomRows + gutterHeight + gutterGap + inset

  val panelBounds: LayoutRect =
    LayoutRect(
      inset,
      top,
      math.max(1, viewport.width - 2 * inset),
      math.max(1, viewport.height - top - bottom)
    )

  val tabBarRect: Option[LayoutRect] =
    Option.when(tabBarHeight > 0)(
      LayoutRect(inset, menuBarHeight + noticeTopRows + inset, panelBounds.width, tabBarHeight)
    )

  val gutterRect: Option[LayoutRect] =
    Option.when(gutterHeight > 0)(
      LayoutRect(inset, viewport.height - noticeBottomRows - inset - gutterHeight, panelBounds.width, gutterHeight)
    )

  /** The extent a docked panel's share of the window is divided from: the viewport less what `inset` takes. */
  val panelViewport: ViewportSize =
    ViewportSize(
      panelBounds.width,
      viewport.height - (2 * inset + tabGap + gutterGap + menuBarHeight + noticeTopRows + noticeBottomRows)
    )

  /** The rows above `panelBounds` that a panel's top edge has no part in: the menu bar, a pushing notice, the margin
    * and the gap below the tab strip.
    */
  val topMargin: Int = menuBarHeight + noticeTopRows + inset + tabGap

object ChromeFrame:

  def of(state: AppState, viewport: ViewportSize): ChromeFrame = withMargin(state, viewport, inset(state))

  private def withMargin(state: AppState, viewport: ViewportSize, margin: Int): ChromeFrame =
    val gutterHeight =
      if LayoutEngine.usesBottomGutter(state) then
        InterfaceDensityMetrics.forDensity(state.persisted.config.interfaceDensity).gutterHeight
      else 0
    val tabBarHeight = if LayoutEngine.showsTabBar(state) then LayoutEngine.TabBarHeight else 0
    val pushed       = NoticeStripLayout.pushedRows(state, viewport, margin)
    val menuBar = if state.runtime.menuBar.shown || state.runtime.titleBar.drawn then LayoutEngine.MenuBarHeight else 0
    ChromeFrame(margin, tabBarHeight, gutterHeight, viewport, pushed.top, pushed.bottom, menuBar)

  /** The window extent a docked panel's size is converted to and from a split ratio against, so a size asked for lands
    * as that many cells: the viewport less what the floating chrome's inset takes, or the viewport itself when the
    * chrome is flush. The margin counts even before the first panel is docked, since that panel brings it.
    */
  def panelViewportSize(state: AppState): Option[ViewportSize] =
    state.runtime.viewportSize.map(viewport => withMargin(state, viewport, floatingMargin(state)).panelViewport)

  /** The margin the chrome keeps round itself, in cells: 0 unless the docked corner style is floating on a pixel
    * surface, and 0 while there is no chrome to float, so a window of text alone keeps all of its room.
    */
  def inset(state: AppState): Int = if hasDockedChrome(state) then floatingMargin(state) else 0

  private def hasDockedChrome(state: AppState): Boolean =
    LayoutEngine.usesBottomGutter(state) || LayoutEngine.showsTabBar(state) || state.pinnedSurfaces.nonEmpty

  private def floatingMargin(state: AppState): Int =
    val floating = state.persisted.config.dockedCornerStyle == DockedCornerStyle.Floating
    if floating && !state.runtime.capabilities.isCellGrid then
      math.ceil(math.max(0.0, state.effectiveUiElementGap)).toInt
    else 0
