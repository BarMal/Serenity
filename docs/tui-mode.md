# TUI Mode

Generated 2026-08-28 for issue #1112, the convergence point of epic #1103 (headless TUI mode).

Serenity runs as either a Swing GUI application or a real terminal application, over the same `AppRuntime` core. `Main` builds one of two capability bundles and closes `AppRuntime.run` over it; neither branch constructs the other shell's window/terminal type.

## Launch mode selection

`LaunchOptions.parse` recognises three bare flags in addition to the existing `--open`/`--file`/positional-path/`--eco` handling:

- `--tui` -- force the terminal shell.
- `--gui` -- force the Swing shell, even when auto-detection would pick the terminal. `--gui` wins if both are passed.
- neither -- auto-detect via `LaunchOptions.resolveTuiMode`, a pure function of the environment:

  > Use the terminal when no display is reachable (`$DISPLAY` and `$WAYLAND_DISPLAY` both unset or blank) **and** stdout is a real terminal (`System.console() != null`). Otherwise use the Swing GUI.

  Requiring stdout to be a real terminal, not just "no display", avoids auto-selecting raw terminal mode against a non-interactive invocation (a script piping stdout, a CI job with neither a display nor a pty) that could never supply keystrokes back. This is the one part of the rule the issue called out as "to be settled in review" -- the precise tradeoff is documented here rather than only in a comment.

`LaunchOptions.detectTuiByDefault`/`isDisplayReachable` are exposed as pure functions and covered directly by `LaunchOptionsSpec`, with no real I/O in the tests.

## The two capability bundles

| Capability | GUI (`Main.runGui`) | TUI (`Main.runTui` / `TuiRuntime.run`) |
|---|---|---|
| `makeInputHandler` | `SwingInputHandler` over the AWT canvas | `TerminalInputHandler` over the JLine terminal |
| `checkResize` / `registerResizeCallback` | `SwingWindow` resize hooks | `TerminalShell`'s `SIGWINCH` handling |
| `renderFull` / `renderCursorOnly` | Swing-specific `Renderer` entry points over `SkiaRenderSurface` | Surface-generic `Renderer` entry points (#1104) over `TerminalRenderSurface` (#1106/#1107) |
| `fileDialog` | `SwingFileDialog` (native chooser) | `None` -- falls back to the in-app save-as/open form (#1110) |
| clipboard | `SystemClipboard.awt` | `ClipboardStrategy.select` (#1111): AWT reuse when a display is reachable, OSC 52 through the terminal writer otherwise, an external CLI tool (`wl-copy`/`xclip`/`xsel`) next, an in-process clipboard as the last resort |
| `awaitExternalQuit` | `swingWin.awaitClose` (window close) | `TerminalShell.awaitExternalQuit` (`SIGINT`, i.e. Ctrl+C at the raw terminal) |
| device-scale provider | `swingWin.detectedDeviceTextScale` | inert stub, `IO.pure(1.0)` -- no device pixel ratio in a cell grid |
| preferred-window-size provider | `swingWin.currentPreferredWindowSize` | inert stub, `IO.pure(None)` -- no window to resize |
| `onFontConfigChanged` | resyncs Swing metrics | inert stub -- typography is inert in cell space |

`TuiRuntime` (`com.serenity.ui.tui.TuiRuntime`) owns the entire TUI bundle and is the only thing `Main`'s TUI branch calls into; it holds no reference to `SwingWindow`, and the GUI branch holds no reference to `TerminalShell`, so the two shells are structurally exclusive (`TuiLaunchWiringSpec`).

## Cursor rendering

`TerminalShell`'s raw-mode setup hides the hardware terminal cursor (#1107), and from then on the caret is the terminal's own cursor (#1170): `TerminalRenderSurface` is the surface's `HardwareCursor`, `RendererCursorOverlay.presentHardwareCursor` hands it the primary caret's cell and style, and a flush emits a cursor-position escape, a DECSCUSR shape/blink escape and `?25h` (show), or `?25l` (hide) when no caret is visible. Because the terminal draws and blinks the caret itself, `Frontend.cursorIdleInterval` is `None` in TUI mode and no idle timer repaints it. A real edit/save/quit session is exercised against a JLine `DumbTerminal` in `TuiRuntimeSpec`.

## Inert config surfaces in TUI mode

Typography (font family/size, ligatures, the proportional prose path) has no visible effect on a fixed-cell terminal surface (epic #1103's accepted degradations). Rather than dropping these controls for good -- which would make it impossible to prepare a config file while running headless -- the command runner's settings surface hides them in TUI mode and brings them back under **Show All Settings**, with their hint text prefixed "Inert in TUI mode -- " (leading, not trailing: the hint column is a fixed share of the panel width and elides from the right, so an appended annotation was never legible on the longer hints):

- The **Typography** group (`settings-typography`) and its font children.

There is no TUI flag in `AppState`. The frontend is chosen once in `Main` and its `FrontendCapabilities` are published into `AppState.Runtime.capabilities` at startup (`AppStartup`, from the `Frontend` that `AppRuntime.run` takes); the settings surface reads `Shell.of(capabilities)` into a `SettingsFrontendFilter`, which decides which rows are shown and which are led by the inert note. `CommandRunner.activate` receives `state.runtime.capabilities` and carries it into `CommandRunnerSettingsGroups.build`. See `CommandRunnerActivationSpec` and `CommandRunnerSettingsGroupsSpec` for coverage.

## Heading levels in cells

A terminal has no heading sizes, so a level left on `auto` climbs a ladder instead (`AppState.effectiveHeadingSettings`, `HeadingStyle.terminalDefault`): level 1 is bold and underlined, 2 bold, 3 bold italic, and levels 4 to 6 bold in the theme's accent, string and muted colours (`secondary` names the string colour), all of which a theme already keeps readable on its background. A graphical session's `auto` is unchanged. Every level can be taken off the ladder under `headings.hN.bold`, `italic`, `underline` and `colour`; the global `headings.colour` sits above the ladder's colours. `headings.hN.underline` is global, so a graphical session underlines too when it is set. Markdown source follows the same ladder on the heading's text, leaving the `#` marker as the theme has it, and the level's bold and italic now apply there as well.

`headings.hN.rule = true` draws a line of box-drawing cells (heavy for level 1, light for 2, dashed for the rest) across the text area in the blank row below the heading. With `space_after` on `auto` a terminal reserves that one row; an explicit `space_after` is honoured as given, and `0` leaves no row to draw in. A rule is only drawn in cells and only under rich-text headings, since a Markdown heading has no row of space in a terminal. The look is pinned by `HeadingStyleTuiSpec`; real-terminal italic support varies, which is why the levels also differ by underline and colour.

## AWT stays non-headless

`Main` never sets `java.awt.headless=true`. AWT clipboard reuse (#1111, used when a display is reachable even in TUI mode) and the planned Markdown preview window (#1113) both depend on a live, window-less AWT toolkit. `Font`/`FontRenderContext` usage (font metrics, `CellMetrics.fromFont`) is headless-safe and unaffected either way; `TerminalRenderSurface.fontRenderContext` is always `None`, which is what drives #1105's cell-fallback rendering path so no AWT window/toolkit API is ever reached from the TUI render path.

The terminal interface must start where no X11, Wayland, GL or font library is installed. `scripts/smoke-test-tui.sh` checks that on the packaged Linux app in a bare container: it edits, opens the command palette, saves and quits, and fails if a display library was loaded (#2413).

## A real, TUI-specific bug this integration found and fixed

Wiring `TerminalShell.awaitExternalQuit` into `AppRuntime.run`'s `coordinateExternalQuit` exposed a genuine hang: `coordinateExternalQuit` races `awaitExternalQuit` against `stateManager.awaitQuit` and cancels whichever side loses. On the ordinary keyboard-driven quit path (Ctrl+Q or EOF), `awaitQuit` wins and `awaitExternalQuit` is the side cancelled -- but `TerminalShell`'s original `awaitExternalQuit` was built directly on `IO.async_` with no cancellation finalizer, and cancelling that fiber never actually completed, hanging the whole runtime forever. `TerminalShell` now completes a `Deferred[IO, Unit]` from the `SIGINT` handler instead (via a `Dispatcher` acquired alongside the shell); `Deferred`'s waiter is removed from its join list on cancellation and returns immediately, matching the pattern `AppRuntimeSpec`'s own passing tests already used for their `awaitExternalQuit` sources. This was caught by `TuiRuntimeSpec`'s end-to-end edit/save/quit test, not by `TerminalShellSpec` in isolation, which only ever completes the `SIGINT` side of that race.

## Known degradations (epic #1103, accepted 2026-08-24)

- Typography controls (font family/size, ligatures, the proportional prose path) are inert in cells -- hidden by default and annotated when Show All Settings brings them back.
- The Swing accessibility bridge does not carry over; terminal screen-reader support is out of scope.
- On terminals without the kitty keyboard protocol, bare-modifier and Ctrl+Shift-style bindings degrade silently (legacy pty encoding destroys the information before it reaches the process) -- see #1109.
- Blur/glow/shadows/rounded corners/inline preview imagery are visual-only losses; the terminal theme supplies ambience instead.

## Manual verification

`serenity --tui somefile.md` in a real terminal: opens the file, accepts typed input, saves on the configured Save binding, and restores the terminal (alternate screen exited, cursor shown) on quit -- exercised automatically in `TuiRuntimeSpec` against a JLine `DumbTerminal`; a real terminal should behave identically since the wiring under test is exactly what `Main.runTui` uses.
