package com.serenity.frontend

import com.serenity.keystroke.KeyboardFidelityTier
import com.serenity.ui.fonts.FontFamilyCatalog

/** Which grid a frontend lays text out on: a real terminal's fixed character cell, or pixels measured from an actual
  * font. Replaces the binary "is this TUI" question everywhere a reducer/model/manager only ever needed this one fact
  * -- whether to wrap/scroll/hit-test on `CellMetrics.cellUnit` or on the owner's measured cell for whatever font a
  * buffer's typography role resolves to. Every real call site still measures its own `CellMetrics` for the font/role it
  * actually cares about (`EditorGeometryProducer`, `CursorViewport`, `MouseTargetCache`) -- this carries no cell-
  * metrics payload of its own, deliberately: a single "the" measurement here could not represent code/prose/UI font
  * roles at once, and a stale or synthetic one would be worse than no payload at all.
  */
enum MetricGrid:
  case Cells
  case Pixels

/** What the pure core (reducers, models) may assume about the frontend currently running, published once into
  * `Runtime.capabilities` at startup (issue #1669) -- never a `Frontend` instance itself, which stays on the effectful
  * shell side as `GuiFrontend`/`TuiFrontend`.
  *
  * Three kinds of concern used to hide behind one plain "is this TUI?" boolean: shell/effect behaviour (cursor-blink
  * scheduling, markdown-preview window vs. pinned panel, log routing -- now [[Frontend.cursorIdleInterval]] and
  * [[Frontend.logRouting]], or a direct `grid` check at the shell boundary), measurement (cell vs. font metrics --
  * [[grid]]), and presentation policy (default gaps, "inert in TUI" hints, [[typography]]). Splitting them means pure
  * code asks the capability it actually needs ("does this surface paint typography?") instead of the frontend's
  * identity ("is this TUI?") -- capabilities can already vary *within* TUI (a mintty session's narrower keyboard tier,
  * issue #1532), which a two-way GUI/TUI split cannot express.
  */
final case class FrontendCapabilities(
    grid: MetricGrid,
    // Font family/size/ligature pickers paint nothing different on a fixed-cell surface (epic #1103).
    typography: Boolean,
    // The keyboard wire protocol actually negotiated (issue #1194/#1320) -- `Full` unconditionally in GUI mode, since
    // a focused Swing window decodes AWT key events directly with no protocol to negotiate.
    keyboardFidelityTier: KeyboardFidelityTier,
    opensFileOrFolder: Boolean = false,
    // Whether starting the platform's file manager shows the user anything: a window always has a screen, a
    // terminal only has one when it runs on a display (over SSH `open`/`xdg-open` would act on the remote machine).
    opensFolderInFileManager: Boolean = false,
    // The families this frontend can draw, per font role; the GUI publishes Skia's list at launch, a frontend that
    // publishes none lists what fontconfig does.
    fontFamilies: FontFamilyCatalog = FontFamilyCatalog.system
):
  def isCellGrid: Boolean = grid == MetricGrid.Cells

  /** What a session publishes into state: these, with what only the launch knows. */
  def published(fileOrFolderOpen: Boolean, fontFamilies: FontFamilyCatalog): FrontendCapabilities =
    copy(opensFileOrFolder = fileOrFolderOpen, fontFamilies = fontFamilies)

object FrontendCapabilities:

  /** Every GUI session's capabilities. */
  val gui: FrontendCapabilities =
    FrontendCapabilities(
      grid = MetricGrid.Pixels,
      typography = true,
      keyboardFidelityTier = KeyboardFidelityTier.Full,
      opensFolderInFileManager = true
    )

  /** Every TUI session's capabilities -- `keyboardFidelityTier` is the one field that actually varies per session,
    * following whatever wire protocol `TerminalShell` negotiated with the real terminal.
    */
  def tui(
    keyboardFidelityTier: KeyboardFidelityTier = KeyboardFidelityTier.Full,
    hasDisplay: Boolean = false
  ): FrontendCapabilities =
    FrontendCapabilities(
      grid = MetricGrid.Cells,
      typography = false,
      keyboardFidelityTier = keyboardFidelityTier,
      opensFolderInFileManager = hasDisplay
    )
