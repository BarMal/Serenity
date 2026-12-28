package com.serenity.app

import java.nio.file.Path

import cats.data.Validated
import cats.syntax.all.*
import com.monovore.decline.{Command, Help, Opts}
import com.serenity.app.RendererChoice.Candidate
import com.serenity.config.{RenderBackendSetting, WaylandRender}
import com.serenity.ui.benchmark.RenderBenchmarkOptions

/** @param showVersion
  *   `--version`: print the build identity and exit without starting the editor. Carried here rather than handled
  *   before parsing so that an unrecognised flag alongside it is still reported, instead of `--version` masking it.
  * @param safeMode
  *   `--safe-mode`: default settings, no session, no language servers, spell check or project tasks, and nothing on
  *   disk touched. See [[SafeMode]].
  * @param smokeTest
  *   `--smoke-test`: open the window, print [[SmokeTest.readyLine]] once the first frame is painted, then quit as if
  *   the window had been closed. Used by CI to prove a packaged app image starts. Always the windowed interface.
  * @param startupProbe
  *   `--startup-probe`: a benchmark hook (#2420), left out of `--help`. Like `--smoke-test` it prints the ready line at
  *   the first painted frame, but instead of quitting it types one character and quits once that keystroke has been
  *   painted, printing [[StartupProbe.interactiveLine]]. The character lands in whatever buffer the start-up opened, so
  *   [[StartupProbe.refusal]] stops it unless safe mode is on or the home carries [[StartupProbe.IsolatedHomeMarker]].
  * @param resetConfig
  *   `--reset-config`: move `config.conf` aside to a timestamped backup before starting. See [[LaunchReset]].
  * @param resetSession
  *   `--reset-session`: move the saved session aside to a timestamped backup before starting. See [[LaunchReset]].
  * @param renderer
  *   `--renderer=auto|skia|skia-raster`: beats `SERENITY_RENDER_BACKEND` and `ui.render.backend`.
  * @param waylandRender
  *   `--wayland-render=skia-raster|xwayland`: beats `SERENITY_WAYLAND_RENDER` and `ui.render.wayland`.
  * @param optimizeRenderer
  *   `--optimize-renderer`: measure the renderer modes on this machine, say which is clearly fastest and quit. See
  *   [[RendererCoordinator]]. `thorough` adds layer+picture to the modes; `apply` writes the recommended mode to
  *   `config.conf`.
  * @param rendererTrial
  *   `--renderer-trial=<mode>`: one trial of `--optimize-renderer`, run by the coordinator in a child process and left
  *   out of `--help` like `--startup-probe`. It types into the window, so [[RendererTrialChild.refusal]] stops it
  *   unless safe mode is on.
  * @param windowHost
  *   the window system the window is opened through: what `--window-host=swing|sdl3` names, or else the platform's
  *   default ([[WindowHostChoice.defaultFor]]) (#2380).
  * @param windowHostNamed
  *   whether `--window-host` named [[windowHost]]. A named host is always the windowed interface, and one that cannot
  *   open fails the launch; the platform's default gives way to the terminal where there is no display, and SDL's to
  *   Swing's window where SDL's cannot open.
  * @param renderBenchmark
  *   `--render-benchmark`: time the Skia layer on one scripted document, print and write the report, and quit without
  *   starting the editor. `None` unless the flag is given.
  * @param startPageFirst
  *   Not a flag: set for a launch that [[StartupProbe.startsOnStartPage]].
  */
final case class LaunchOptions(
    openPaths: List[Path] = Nil,
    eco: Boolean = false,
    tui: Boolean = false,
    gui: Boolean = false,
    alpha: Boolean = false,
    showVersion: Boolean = false,
    safeMode: Boolean = false,
    smokeTest: Boolean = false,
    resetConfig: Boolean = false,
    resetSession: Boolean = false,
    renderer: Option[RenderBackendSetting] = None,
    waylandRender: Option[WaylandRender] = None,
    renderBenchmark: Option[RenderBenchmarkOptions] = None,
    startupProbe: Boolean = false,
    optimizeRenderer: Boolean = false,
    thorough: Boolean = false,
    apply: Boolean = false,
    rendererTrial: Option[Candidate] = None,
    windowHost: WindowHostChoice = WindowHostChoice.defaultFor(sys.props.getOrElse("os.name", "")),
    windowHostNamed: Boolean = false,
    startPageFirst: Boolean = false
):
  /** The file the first frame shows, and those that open behind that frame. */
  def openPath: Option[Path]     = if startPageFirst then None else openPaths.headOption
  def extraOpenPaths: List[Path] = if startPageFirst then openPaths else openPaths.drop(1)

  def windowHostRequest: WindowHostRequest = WindowHostRequest(windowHost, windowHostNamed)

  /** Launches that asked for the window by name, so the terminal is no answer to them. */
  def forcesWindow: Boolean =
    gui || smokeTest || startupProbe || rendererTrial.isDefined || windowHostNamed

  /** Runs that quit themselves, so closing their window ends the run outright rather than asking about unsaved work. */
  def endsItself: Boolean = smokeTest || startupProbe || rendererTrial.isDefined

object LaunchOptions:

  /** Taken out of the arguments before decline sees them, so it is in no help or usage text. */
  private val StartupProbeFlag = "--startup-probe"

  private val RendererTrialPrefix = "--renderer-trial="

  /** `--open`/`--file` first, then any bare paths, which a file manager passes several of for a multi-file selection.
    */
  private val open: Opts[List[Path]] =
    (
      Opts
        .option[Path]("open", "Open this file or folder on startup.", metavar = "path")
        .orElse(Opts.option[Path]("file", "Open this file or folder on startup (alias for --open).", metavar = "path"))
        .orNone,
      Opts.arguments[Path]("path").orEmpty
    ).mapN((flagged, bare) => flagged.toList ++ bare)

  private val eco: Opts[Boolean] =
    Opts.flag("eco", "Save power: lower frame rate, steady caret, no chapter ghosts, slower background checks.").orFalse

  private val tui: Opts[Boolean] =
    Opts.flag("tui", "Force the terminal interface.").orFalse

  private val gui: Opts[Boolean] =
    Opts.flag("gui", "Force the windowed interface. Wins over --tui.").orFalse

  private val alpha: Opts[Boolean] =
    Opts.flag("alpha", "Enable gated experimental features.").orFalse

  private val version: Opts[Boolean] =
    Opts.flag("version", "Print the build identity and exit.").orFalse

  private val safeMode: Opts[Boolean] =
    (
      Opts
        .flag(
          "safe-mode",
          "Start with default settings and without the saved session, language servers, spell check or project " +
            "tasks. Nothing on disk is changed. Offered automatically when recent starts did not finish starting."
        )
        .orFalse,
      Opts.flag("safe", "Alias for --safe-mode.").orFalse
    ).mapN(_ || _)

  private val smokeTest: Opts[Boolean] =
    Opts
      .flag(
        "smoke-test",
        "Open the window, print a ready line once the first frame is painted, then quit. Used to check a packaged build."
      )
      .orFalse

  private val resetConfig: Opts[Boolean] =
    Opts
      .flag(
        "reset-config",
        "Move config.conf aside to a timestamped backup, then start with default settings."
      )
      .orFalse

  private val resetSession: Opts[Boolean] =
    Opts
      .flag(
        "reset-session",
        "Move the saved session aside to a timestamped backup folder, then start without it."
      )
      .orFalse

  private val windowHost: Opts[Option[WindowHostChoice]] =
    Opts
      .option[String](
        "window-host",
        "Which window system opens the window: sdl3, the default on Linux, or swing, the default elsewhere and the " +
          "way back when SDL's window misbehaves.",
        metavar = "swing|sdl3"
      )
      .mapValidated(key =>
        WindowHostChoice.fromKey(key).toValidNel(s"Unknown window host '$key'; expected swing, sdl3.")
      )
      .orNone

  private val renderer: Opts[Option[RenderBackendSetting]] =
    Opts
      .option[String](
        "renderer",
        "Which renderer paints the window: auto, skia or skia-raster. Beats SERENITY_RENDER_BACKEND and " +
          "ui.render.backend.",
        metavar = "auto|skia|skia-raster"
      )
      .mapValidated(value =>
        RenderBackendSetting
          .fromConfigKey(value)
          .toValidNel(s"Unknown renderer '$value'; expected auto, skia or skia-raster.")
      )
      .orNone

  private val waylandRender: Opts[Option[WaylandRender]] =
    Opts
      .option[String](
        "wayland-render",
        "What a Wayland session does when Skia would paint the window: skia-raster (Skia on the CPU under native " +
          "Wayland) or xwayland (X11 toolkit, so Skia can use the GPU). " +
          "Beats SERENITY_WAYLAND_RENDER and ui.render.wayland.",
        metavar = "skia-raster|xwayland"
      )
      .mapValidated(value =>
        WaylandRender
          .fromConfigKey(value)
          .toValidNel(s"Unknown Wayland render '$value'; expected skia-raster or xwayland.")
      )
      .orNone

  private val renderBenchmark: Opts[Option[RenderBenchmarkOptions]] =
    val defaults = RenderBenchmarkOptions()
    (
      Opts
        .flag(
          "render-benchmark",
          "Time the Skia layer on one scripted document, print and save the report, then quit."
        )
        .orFalse,
      Opts
        .option[String]("render-benchmark-size", "Window size for --render-benchmark.", metavar = "WIDTHxHEIGHT")
        .mapValidated(value => RenderBenchmarkOptions.parseSize(value).toValidatedNel)
        .orNone,
      Opts
        .option[Int]("render-benchmark-frames", "Frames timed per scenario for --render-benchmark.", metavar = "count")
        .mapValidated(count => Validated.condNel(count > 0, count, "--render-benchmark-frames must be at least 1."))
        .orNone,
      Opts
        .option[Int]("render-benchmark-warmup", "Frames drawn untimed first, per scenario.", metavar = "count")
        .mapValidated(count => Validated.condNel(count >= 0, count, "--render-benchmark-warmup cannot be negative."))
        .orNone
    ).mapN { (on, size, frames, warmup) =>
      Option.when(on)(
        RenderBenchmarkOptions(
          size.fold(defaults.widthPx)(_._1),
          size.fold(defaults.heightPx)(_._2),
          frames.getOrElse(defaults.frames),
          warmup.getOrElse(defaults.warmup)
        )
      )
    }

  private val optimizeRenderer: Opts[Boolean] =
    Opts
      .flag(
        "optimize-renderer",
        "Measure the renderers on this machine, recommend the clearly fastest and quit. It takes about 12 minutes " +
          "(18 with --thorough), opens windows and types into them: leave the keyboard and mouse alone."
      )
      .orFalse

  private val thorough: Opts[Boolean] =
    Opts.flag("thorough", "With --optimize-renderer, also measure the Skia layer with picture frames.").orFalse

  private val apply: Opts[Boolean] =
    Opts
      .flag(
        "apply",
        "With --optimize-renderer, write a recommended renderer to config.conf instead of only printing it."
      )
      .orFalse

  val command: Command[LaunchOptions] =
    Command("serenity", "A calm text editor.")(
      (
        open,
        eco,
        tui,
        gui,
        alpha,
        version,
        safeMode,
        smokeTest,
        resetConfig,
        resetSession,
        renderer,
        waylandRender,
        renderBenchmark,
        optimizeRenderer,
        thorough,
        apply,
        windowHost
      ).mapN {
        (
          open,
          eco,
          tui,
          gui,
          alpha,
          version,
          safeMode,
          smokeTest,
          resetConfig,
          resetSession,
          renderer,
          wayland,
          benchmark,
          optimize,
          thorough,
          apply,
          host
        ) =>
          LaunchOptions(
            open,
            eco,
            tui,
            gui,
            alpha,
            version,
            safeMode,
            smokeTest,
            resetConfig,
            resetSession,
            renderer,
            wayland,
            benchmark,
            optimizeRenderer = optimize,
            thorough = thorough,
            apply = apply,
            windowHost = host.getOrElse(WindowHostChoice.defaultFor(osNameProperty)),
            windowHostNamed = host.isDefined
          )
      }.mapValidated(options =>
        Validated.condNel(
          (!options.thorough && !options.apply) || options.optimizeRenderer,
          options,
          "--thorough and --apply need --optimize-renderer."
        )
      )
    )

  /** `Left` carries the text to print. `Help.errors` distinguishes the two reasons: empty for a `--help` request,
    * non-empty for an argument the parser rejected -- which is what lets the caller exit zero for one and non-zero for
    * the other.
    *
    * This replaces a hand-rolled parser that swallowed everything it did not understand: `--unknown notes.md` silently
    * opened nothing at all, `--open` with no path started with no file, and a misspelled flag was indistinguishable
    * from a correct one. Issue #1280.
    */
  def parse(args: List[String], osName: String = osNameProperty): Either[Help, LaunchOptions] =
    val (probe, afterProbe) = args.partition(_ == StartupProbeFlag)
    val (trial, rest)       = afterProbe.partition(_.startsWith(RendererTrialPrefix))
    for
      candidate <- hidden(trial, RendererTrialPrefix, "renderer trial mode", Candidate.values.toList)(_.label)
      options   <- command.parse(rest, sys.env)
    yield options.copy(
      startupProbe = probe.nonEmpty,
      rendererTrial = candidate,
      windowHost = if options.windowHostNamed then options.windowHost else WindowHostChoice.defaultFor(osName)
    )

  /** The value of the last of `flags`, which all start with `prefix`, or the help text saying what it could be. */
  private def hidden[A](flags: List[String], prefix: String, what: String, choices: List[A])(
    keyOf: A => String
  ): Either[Help, Option[A]] =
    flags.lastOption.map(_.drop(prefix.length)).traverse { key =>
      choices
        .find(keyOf(_) == key)
        .toRight(
          Help
            .fromCommand(command)
            .withErrors(List(s"Unknown $what '$key'; expected ${choices.map(keyOf).mkString(", ")}."))
        )
    }

  /** Whether this launch should use the terminal shell rather than Swing.
    *
    * `--smoke-test` and `--startup-probe` always use the window, as `--gui` does. `--gui` always wins when both flags
    * are given -- it exists specifically to force the Swing path even when auto-detection would otherwise pick the
    * terminal (see issue #1112). Absent an explicit flag, the terminal is used only when there is no display to put a
    * window on (`$DISPLAY` and `$WAYLAND_DISPLAY` both unset/empty) *and* stdout is actually a terminal a person can
    * interact with -- a display-less, non-interactive invocation (e.g. a script piping stdout, or a CI job with neither
    * a display nor a pty) falls through to the GUI path rather than silently entering raw terminal mode against a
    * stream that can never supply keystrokes.
    */
  def resolveTuiMode(
    options: LaunchOptions,
    env: Map[String, String] = sys.env,
    stdoutIsTty: Boolean = System.console() != null,
    osName: String = osNameProperty
  ): Boolean =
    if options.forcesWindow then false
    else if options.tui then true
    else detectTuiByDefault(env, stdoutIsTty, osName)

  def detectTuiByDefault(
    env: Map[String, String],
    stdoutIsTty: Boolean,
    osName: String = osNameProperty
  ): Boolean =
    !isDisplayReachable(env, osName) && stdoutIsTty

  /** Whether a display Serenity could put a Swing window on is reachable -- also used by the TUI clipboard strategy
    * (#1111) to choose AWT reuse over a terminal-local fallback. `$DISPLAY`/`$WAYLAND_DISPLAY` are X11/Wayland (Linux)
    * signals only; on Windows and macOS a desktop display is always present, so their absence must not force the TUI --
    * otherwise launching from any Windows console (PowerShell/cmd, where those vars are never set) drops into the
    * terminal UI unexpectedly.
    */
  def isDisplayReachable(env: Map[String, String], osName: String = osNameProperty): Boolean =
    if isDesktopDisplayOs(osName) then true
    else env.get("DISPLAY").exists(_.nonEmpty) || env.get("WAYLAND_DISPLAY").exists(_.nonEmpty)

  private def osNameProperty: String = sys.props.getOrElse("os.name", "")

  private def isDesktopDisplayOs(osName: String): Boolean =
    val normalized = osName.toLowerCase
    normalized.contains("win") || normalized.contains("mac") || normalized.contains("darwin")
