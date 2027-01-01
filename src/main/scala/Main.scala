import java.io.PrintStream
import java.nio.file.Path

import scala.concurrent.duration.Duration

import cats.effect.*
import cats.effect.unsafe.IORuntimeConfig
import cats.syntax.all.*
import com.serenity.app.*
import com.serenity.app.instance.{LaunchRole, SingleInstance}
import com.serenity.config.{AppConfig, ConfigManager, LaunchConfigRead, RenderBackendPeek}
import com.serenity.diagnostics.{
  CrashRecord,
  FrameKind,
  FrameTimings,
  LogLocation,
  LogMigration,
  PreviousRun,
  ProcessEnding,
  RuntimeIdentity,
  ShutdownLedger,
  ShutdownTrace,
  ShutdownWatchdog,
  Trace,
  TuiConsoleLogFilter
}
import com.serenity.frontend.{Frontend, FrontendRuntime, GuiFrontend}
import com.serenity.input.{FileDropHandler, ImeDiagnostics, WindowClipboards}
import com.serenity.io.{FileDialog, FileDialogSelection}
import com.serenity.rope.Balance
import com.serenity.session.{SessionDecodes, SessionManager}
import com.serenity.state.manager.{WindowFrame, WindowFullScreen}
import com.serenity.state.models.RestartMode
import com.serenity.state.reducers.CompositionPreview
import com.serenity.ui.accessibility.{AccessibilitySnapshot, AccessibilitySync}
import com.serenity.ui.benchmark.RenderBenchmark
import com.serenity.ui.host.InputSettings
import com.serenity.ui.layout.{ViewportSize, WindowTitle}
import com.serenity.ui.renderer.{CacheSlots, FrameSurfaceFactory, PaintExecutionContext}
import com.serenity.ui.skia.{FontFamilyStore, RememberedFontFamilies, SkiaTextMeasurer}
import com.serenity.ui.tui.{TerminalShell, TuiRuntime}
import fs2.Stream
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{Logger, LoggerFactory, LoggerName}

given Balance = Balance.default

object Main extends IOApp:

  // Hibernate/restore causes a wall-clock jump that makes every fiber appear stalled, flooding stderr
  // with starvation warnings and corrupting the TUI display. An interactive editor has no latency SLA
  // that the checker could meaningfully enforce, so disable it.
  override def runtimeConfig: IORuntimeConfig =
    ShutdownWatchdog.withHookTimeout(super.runtimeConfig.copy(cpuStarvationCheckInitialDelay = Duration.Inf))

  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  def run(args: List[String]): IO[ExitCode] =
    // The terminal stream as it is now: a TUI launch silences System.err, and a failure must still reach a person.
    val console = System.err
    // An unparseable command line is reported and nothing is started. `Help.errors` is empty for a `--help` request
    // and non-empty for a rejected argument, which is the difference between exiting zero and exiting non-zero.
    LaunchOptions.parse(args) match
      case Left(help) =>
        IO(System.err.println(help)).as(if help.errors.isEmpty then ExitCode.Success else ExitCode.Error)
      case Right(OneShot(command)) => command
      case Right(options) if LaunchRefusal(options).nonEmpty =>
        IO(LaunchRefusal(options).foreach(System.err.println)).as(ExitCode.Error)
      case Right(_) if LaunchEnvironment.problems(sys.env).nonEmpty =>
        IO(LaunchEnvironment.problems(sys.env).foreach(System.err.println)).as(ExitCode.Error)
      case Right(options) if options.renderBenchmark.isDefined =>
        // The benchmark opens its own windows, so the toolkit is settled first, but no editor, session or config is.
        GraphicsStartup
          .current(GraphicsStartup.launchOf(options))
          .flatMap(graphics =>
            options.renderBenchmark.fold(IO.pure(ExitCode.Error))(
              RenderBenchmark.run(
                _,
                java.nio.file.Path.of("."),
                System.out,
                SkiaTextMeasurer.forLayout,
                startup =
                  s"toolkit ${graphics.toolkit.choice} (${graphics.toolkit.reason}); ${graphics.backend.logLine}",
                windowSystem = RenderBenchmarkWindows.forHost(options.windowHost)
              )
            )
          )
          .handleErrorWith(
            reportStartupFailure(failureDialog(!LaunchOptions.resolveTuiMode(options), options), console)
          )
      case Right(options) =>
        // Before anything else: the toolkit is fixed the moment the first java.awt class initialises, and the choice
        // depends on the renderer, so both are settled together here.
        val startup = GraphicsStartup.launchOf(options)
        GraphicsStartup.configReadAhead(startup).flatMap { ahead =>
          GraphicsStartup.current(startup, ahead.fold(RenderBackendPeek.read())(_.renderSettings)).attempt.flatMap {
            case Left(error) =>
              reportStartupFailure(failureDialog(!LaunchOptions.resolveTuiMode(options), options), console)(error)
            case Right(graphics) =>
              IO(
                System.setProperty(
                  RuntimeIdentity.ToolkitProperty,
                  s"${graphics.toolkit.choice} (${graphics.toolkit.reason})"
                )
              ) >>
                // Only once the toolkit is settled: decoding the icons initialises java.awt classes.
                GuiWindowSelection.prepare(options.windowHost, graphics.windowed) >>
                IO(new ShutdownWatchdog(ShutdownLedger.recording()))
                  .flatMap { watchdog =>
                    IO(watchdog.installSignalDump()) >>
                      ProcessEnding.natively(
                        launchUntilSettled(options, graphics, DesktopEvents.forHost(options.windowHost), ahead)(using
                          watchdog
                        )
                      )
                  }
                  .handleErrorWith(reportStartupFailure(failureDialog(graphics.windowed, options), console))
          }
        }

  /** Anything that ends the launch before or outside the editor's own supervision: a crash file and, for a window
    * launch, a native dialog, since a packaged app has no terminal to print to.
    */
  private def failureDialog(windowed: Boolean, options: LaunchOptions): StartupFailureDialog =
    StartupFailureDialog.forLaunch(windowed, options.windowHost)

  private def reportStartupFailure(dialog: StartupFailureDialog, console: PrintStream)(error: Throwable): IO[ExitCode] =
    for
      at <- IO.realTimeInstant
      _  <- LoggerFactory[IO].getLogger(using LoggerName("Main")).error(error)("[STARTUP] Failed before the editor ran")
      _ <- StartupFailure.report(
        error,
        RuntimeIdentity.current,
        CrashRecord(LogLocation.current),
        at,
        StartupFailureDialog.show(dialog, new serenity(_)),
        line => IO(console.println(line))
      )
    yield ExitCode.Error

  /** A restart ends the running editor and starts the next one in this same JVM, so the terminal and the toolkit choice
    * carry straight over; the single-instance lock is released and taken again by the next launch. It drops the
    * one-shot resets.
    */
  private def launchUntilSettled(
    options: LaunchOptions,
    graphics: GraphicsStartup.Resolved,
    desktop: DesktopEvents,
    configAhead: Option[LaunchConfigRead]
  )(using watchdog: ShutdownWatchdog): IO[ExitCode] =
    Ref.of[IO, Option[RestartMode]](None).flatMap { restartRequested =>
      launch(options, graphics, desktop, configAhead, mode => restartRequested.set(Some(mode))) >> restartRequested.get
        .flatMap {
          case Some(mode) =>
            watchdog.disarm >> launchUntilSettled(
              options.copy(safeMode = mode == RestartMode.InSafeMode, resetConfig = false, resetSession = false),
              graphics,
              desktop,
              None
            )
          case None => IO.pure(ExitCode.Success)
        }
    }

  private def launch(
    launchOptionsForLogging: LaunchOptions,
    graphics: GraphicsStartup.Resolved,
    desktop: DesktopEvents,
    configAhead: Option[LaunchConfigRead],
    requestRestart: RestartMode => IO[Unit]
  )(using watchdog: ShutdownWatchdog): IO[ExitCode] =
    // #1215/#1669: must run before the `given logger` below logs anything -- it initialises logback and attaches the
    // console filter before the very first event a TUI launch could otherwise leak onto the terminal surface it is
    // about to take over. The real `GuiFrontend`/`TuiFrontend` instance doesn't exist yet this early (constructing one
    // means acquiring the Swing window or terminal resource, below) -- `Frontend.guiLogRouting`/`tuiLogRouting` are
    // exactly what those instances' own `logRouting` would answer, without needing one built.
    TuiConsoleLogFilter.installOnActiveLogback(
      if graphics.windowed then Frontend.guiLogRouting else Frontend.tuiLogRouting
    )

    given logger: org.typelevel.log4cats.Logger[IO] = LoggerFactory[IO].getLogger(using LoggerName("Main"))
    given ShutdownLedger                            = watchdog.ledger

    val build = RuntimeIdentity.current
    for
      _         <- BuildLogLines.announce
      _         <- logger.info(s"[TOOLKIT] ${graphics.toolkit.choice} (${graphics.toolkit.reason})")
      _         <- logger.info(s"[RENDER] ${graphics.backend.logLine}")
      _         <- logger.info(s"[LOGS] Writing to ${LogLocation.current}")
      _         <- migrateEarlierLogs
      _         <- SwingPipelineDefaults.installSafeDefaults()
      _         <- IO(CrashReporter.install(CrashRecord(LogLocation.current), build))
      requested <- IO(launchOptionsForLogging.openPaths.map(_.toAbsolutePath.normalize))
      // #2023: settled before anything reads or writes the session, which only one process may own.
      instances = SingleInstance.forConfigDirectory(SessionManager.defaultSessionRoot(), logger)
      // macOS hands Finder opens and Cmd-Q to the desktop rather than argv, and the handlers must be in place before
      // the claim so an open that launched this process is not lost. A terminal launch never touches the desktop.
      gui = graphics.windowed
      _ <- (for
        hooks <- ShutdownTrace.traced("desktop hooks")(DesktopHooks.install(desktop, gui))
        role  <- ShutdownTrace.traced("instance claim")(SingleInstance.claim(instances, requested, logger))
      yield (hooks, role)).use {
        case (hooks, LaunchRole.Forwarded) =>
          DesktopHooks.forwardQueued(hooks, instances.forward, DesktopHooks.Grace) >> reportForwarded(requested)
        case (hooks, role) =>
          runAs(
            role,
            launchOptionsForLogging,
            configAhead,
            requestRestart,
            hooks,
            graphics.display,
            graphics.backend
          )
      }
    yield ExitCode.Success

  /** Logs used to go to `~/.serenity`; they move once, so the new folder holds the whole history. */
  private def migrateEarlierLogs(using logger: Logger[IO]): IO[Unit] =
    LogMigration.migrate(LogLocation.currentLegacy, LogLocation.current).flatMap { moved =>
      moved.traverse_(path => logger.info(s"[LOGS] Moved an earlier log to $path"))
    }

  private def reportForwarded(paths: List[Path])(using logger: Logger[IO]): IO[Unit] =
    val message =
      if paths.isEmpty then "Serenity is already running; its window was brought forward."
      else s"Serenity is already running; opened ${paths.mkString(", ")} there."
    logger.info(s"[INSTANCE] $message") >> IO.println(message)

  /** Everything here follows the instance claim: a launch that handed its files to the running one has already
    * returned, so it records no start attempt and moves no file.
    */
  private def runAs(
    role: LaunchRole,
    launchOptions: LaunchOptions,
    configAhead: Option[LaunchConfigRead],
    requestRestart: RestartMode => IO[Unit],
    hooks: DesktopHooks,
    display: GraphicsStartup.Display,
    render: RenderBackendSelection.Decision
  )(using
    logger: Logger[IO],
    watchdog: ShutdownWatchdog
  ): IO[Unit] =
    val store = CrashRecord(LogLocation.current)
    TrialDocument.opensFor(launchOptions).use { opens =>
      val options = launchOptions.copy(openPaths = opens)
      role match
        case LaunchRole.Primary(_) =>
          // Leaving by any route but a lost process clears the marker; a crash caught on the way leaves its own file.
          recordRun(store)
            .flatMap(runPlanned(role, options, configAhead, requestRestart, hooks, display, render, store, _))
            .guarantee(store.markCleanExit)
        case _ =>
          runPlanned(role, options, configAhead, requestRestart, hooks, display, render, store, PreviousRun.Clean)
    }

  /** How the last run ended, read before this one marks itself as running. */
  private def recordRun(store: CrashRecord): IO[PreviousRun] =
    for
      at       <- IO.realTimeInstant
      previous <- store.previousRun(RuntimeIdentity.current, at)
      _        <- store.acknowledge >> store.markRunning(RuntimeIdentity.current, at)
    yield previous

  private def runPlanned(
    role: LaunchRole,
    launchOptions: LaunchOptions,
    configAhead: Option[LaunchConfigRead],
    requestRestart: RestartMode => IO[Unit],
    hooks: DesktopHooks,
    display: GraphicsStartup.Display,
    render: RenderBackendSelection.Decision,
    store: CrashRecord,
    previousRun: PreviousRun
  )(using logger: Logger[IO], watchdog: ShutdownWatchdog): IO[Unit] =
    for
      startedAt <- IO.realTimeInstant
      (configMoved, sessionMoved) <- LaunchReset.applyRequested(
        launchOptions,
        ownsSession = role.sessionRootOverride.isEmpty,
        ConfigManager.defaultConfigPath,
        SessionManager.defaultSessionRoot(),
        startedAt
      )
      unfinishedStarts <- StartupCrashGuard.countStart(launchOptions.safeMode)
      plan = StartupRecovery
        .plan(
          launchOptions,
          StartupCrashGuard.decide(unfinishedStarts, launchOptions.safeMode),
          configMoved,
          sessionMoved,
          previousRun
        )
        .copy(crashRecorder = StartupRecovery.crashRecorderFor(store))
        .withSkiaFallback(render)
      configResult           <- LaunchConfigLoad(plan.safeMode, configMoved.nonEmpty, configAhead)
      (loaded, configNotice) <- LaunchConfigLoad.reported(configResult)
      opens                  <- LaunchOpens.resolve(launchOptions.openPaths)
      _                      <- opens.notice.traverse_(logger.warn(_))
      appConfig = LaunchConfig.resolved(loaded.config, launchOptions)
      _                         <- MemoryCompaction.apply(appConfig.surfaceConfig.memoryCompactionEnabled)
      (askedPlan, reviewNotice) <- LayoutOverrideReview.planned(plan, configLoaded = configResult.isRight, appConfig)
      startup = Startup(
        askedPlan,
        requestRestart,
        StartupCrashGuard.markStarted(StartupCrashGuard.defaultMarker),
        render.backend.configKey
      )
      // The scratch session of safe mode replaces an isolated one, so only the notice that is still true is shown.
      instanceNotice = Option.unless(plan.safeMode)(role.notice).flatten
      notice = plan.noticeWith(
        Option((configNotice.toList ++ reviewNotice ++ instanceNotice ++ opens.notice).mkString(" ")).filter(_.nonEmpty)
      )
      // The first file opens as part of startup; the folder and the other files open as a later launch's would.
      startupOptions = launchOptions.copy(
        openPaths = opens.files,
        startPageFirst = StartupProbe.startsOnStartPage(launchOptions, sys.props.toMap)
      )
      _ <- SafeMode.sessionRootFor(plan).use { scratchRoot =>
        val session = SessionChoice(
          scratchRoot.orElse(role.sessionRootOverride),
          Stream.emit(opens.root.toList ++ startupOptions.extraOpenPaths).filter(_.nonEmpty) ++ hooks.opensFor(role),
          hooks
        )
        display.route(
          surfaces => runGui(appConfig, startupOptions, notice, startup, session, surfaces),
          runTui(appConfig, startupOptions, notice, startup, session)
        )
      }
      _ <- startup.markStarted
    yield ()

  /** What the recovery plan adds to a launch beyond the config: the plan itself, how to ask for a restart, and what to
    * do once the first frame is painted.
    */
  final private case class Startup(
      plan: StartupRecovery.Plan,
      requestRestart: RestartMode => IO[Unit],
      markStarted: IO[Unit],
      backend: String
  )

  /** Which session this process may write, and the files later launches and the desktop (via the window) hand it. */
  final private case class SessionChoice(
      rootOverride: Option[Path],
      forwardedOpens: Stream[IO, List[Path]],
      desktop: DesktopHooks
  )

  /** The TUI launch path (issue #1112): a real system terminal via [[TerminalShell.resource]], restored on every exit
    * path by that `Resource`'s release. This branch never references `SwingWindow` -- the terminal capability bundle
    * lives entirely in [[TuiRuntime]], which owns no such reference either.
    */
  private def runTui(
    appConfig: AppConfig,
    launchOptions: LaunchOptions,
    configNotice: Option[String],
    startup: Startup,
    session: SessionChoice
  )(using
    logger: Logger[IO],
    loggerFactory: LoggerFactory[IO],
    watchdog: ShutdownWatchdog
  ): IO[Unit] =
    // Silence raw System.err writes so they never corrupt the alternate-screen TUI surface. logback's console
    // appender is already suppressed by TuiConsoleLogFilter; this catches any direct System.err traffic that
    // bypasses the logging framework (CE3 stall checker, JVM internals). Crash info is preserved by CrashReporter.
    given ShutdownLedger = watchdog.ledger
    IO(System.setErr(new java.io.PrintStream(java.io.OutputStream.nullOutputStream()))) >>
      TuiRuntime.run(
        shell = ShutdownTrace.traced("terminal")(TerminalShell.resource),
        appConfig = appConfig,
        openPath = launchOptions.openPath,
        configPersistencePath = startup.plan.configPersistencePath(ConfigManager.defaultConfigPath),
        hasDisplay = LaunchOptions.isDisplayReachable(sys.env),
        sessionRootOverride = session.rootOverride,
        configNotice = configNotice,
        recovery = startup.plan,
        restarter = Some(startup.requestRestart),
        onFirstFrame = startup.markStarted,
        forwardedOpens = session.forwardedOpens,
        onQuitPersisted = watchdog.armHalt()
      )

  /** The GUI launch path: opens the [[GuiWindow]] the launch chose and closes `AppRuntime.run`'s capabilities over it.
    */
  private def runGui(
    appConfig: AppConfig,
    launchOptions: LaunchOptions,
    configNotice: Option[String],
    startup: Startup,
    session: SessionChoice,
    surfaces: () => FrameSurfaceFactory
  )(using
    logger: Logger[IO],
    loggerFactory: LoggerFactory[IO],
    watchdog: ShutdownWatchdog
  ): IO[Unit] =
    given ShutdownLedger = watchdog.ledger
    // A returning user's saved session is decoded while the fonts, display and window come up, not after (#2422). The
    // prefetch is never joined: it ends by itself, and the first caller joins its decode or starts its own.
    val sessionDecodes = SessionDecodes()
    for
      _ <- sessionDecodes.prefetchCurrent(session.rootOverride.getOrElse(SessionManager.defaultSessionRoot())).start
      smokeReady <- Deferred[IO, Unit]
      sharedSlots = new CacheSlots
      displayState <- RuntimeDisplayState.createSharing(appConfig.editorConfig.fontConfig, sharedSlots)
      initialDisplay = displayState.snapshot
      _ <- (
        ShutdownTrace.traced("window")(
          GuiWindowSelection.open(
            launchOptions.windowHostRequest,
            GuiWindowSelection.Opening(
              initialDisplay.codeMetrics,
              initialDisplay.uiMetrics,
              appConfig,
              host => FrameTimings(backend = host.timedAs(startup.backend)),
              startup.plan.windowTitle,
              reason => logger.warn(s"[WINDOW] $reason"),
              session.desktop.windowOpens,
              surfaces,
              new serenity(_)
            )
          )
        ),
        ShutdownTrace.traced("paint executor")(PaintExecutionContext.resource),
        FileDrops.create(description => logger.info(s"[DROP] $description"))
      ).tupled
        .use { (opened, paintEc, drops) =>
          import opened.window.{host, painter}
          val frameTimings        = opened.frameTimings
          val fileDialogSelection = FileDialogSelection.forThisProcess(appConfig.fileDialogMode)
          val fileDialog          = host.fileDialog(fileDialogSelection)
          val fontFamilies        = RememberedFontFamilies.in(FontFamilyStore(FontFamilyStore.defaultPath))
          val showFonts = (fonts: com.serenity.ui.fonts.FontLoader.FontConfig) =>
            displayState.update(fonts) >> IO.blocking {
              val display = displayState.snapshot
              host.control.updateMetrics(display.codeMetrics, display.uiMetrics)
            }
          val installFileDrop = IO(host.control.installFileDrop(FileDropHandler(drops.dropped, drops.offered)))

          def syncDisplayMetrics(): IO[Unit] =
            Trace.timed("render.syncDisplayMetrics") {
              IO {
                val display = displayState.snapshot
                if host.view.metrics != display.codeMetrics then
                  host.control.updateMetrics(display.codeMetrics, display.uiMetrics)
              }
            }

          def syncChromeTheme(state: com.serenity.state.models.AppState): IO[Unit] =
            Trace.timed("render.syncChromeTheme") {
              IO(host.control.updateChromeTheme(state.persisted.theme)) >>
                IO(host.control.setTitle(WindowTitle.from(state)))
            }

          AccessibilitySync.empty.flatMap { accessibilitySync =>
            def syncAccessibility(state: com.serenity.state.models.AppState)(viewport: ViewportSize): IO[Unit] =
              Trace.timed("render.syncAccessibility") {
                accessibilitySync
                  .sync(state)(previous => IO(AccessibilitySnapshot.from(state, viewport, previous)))
                  .flatMap(snapshot => IO(host.control.updateAccessibility(snapshot)))
              }

            val announceFirstFrame: IO[Unit] =
              StartupProbe.firstFrame(
                launchOptions,
                smokeReady,
                StartupProbe.run(
                  inject = StartupProbe.beforeFirstKey(sys.props.toMap) >> IO(frameTimings.keyLatency.keepOn()) >>
                    host.typeCharacter(StartupProbe.TypedChar),
                  keyPainted = IO.fromCompletableFuture(IO(frameTimings.keyLatency.firstKeyPainted)),
                  quit = smokeReady,
                  timeout = StartupProbe.Timeout,
                  practice = StartupProbe.practice(host.typeCharacter, sys.props.toMap)
                )
              ) >> RendererTrialLaunch
                .firstFrame(launchOptions, host, startup.backend, smokeReady, frameTimings = frameTimings)

            val frontendRuntime = FrontendRuntime(
              inputHandler = router =>
                host.inputHandler(
                  router,
                  InputSettings(
                    () => host.view.metrics,
                    () => displayState.uiMetrics,
                    () => router.wheelScrollLines,
                    frameTimings,
                    ImeDiagnostics.fromEnvironment(sys.env)
                  )
                ),
              renderFull = (state, vis, cc, damage, caches) =>
                frameTimings.timedFrame(FrameKind.Full, paintEc)(
                  syncDisplayMetrics() >> syncChromeTheme(state) >> IO(host.view.viewportSize),
                  IO(
                    painter.paintFull(
                      CompositionPreview.displayed(state, caches.compositionRevisions),
                      vis,
                      cc,
                      displayState.snapshot,
                      damage,
                      caches
                    )
                  ),
                  syncAccessibility(state)
                ),
              renderCursorOnly = (state, vis, cc, damage, caches) =>
                frameTimings.timedFrame(FrameKind.CursorOnly, paintEc)(
                  syncDisplayMetrics() >> syncChromeTheme(state) >> IO(host.view.viewportSize),
                  IO(
                    painter.paintCursor(
                      CompositionPreview.displayed(state, caches.compositionRevisions),
                      vis,
                      cc,
                      displayState.snapshot,
                      damage,
                      caches
                    )
                  ),
                  syncAccessibility(state)
                ),
              frameTimings = frameTimings,
              menus = host
                .menus(appConfig.menuBarMode)
                .map(open => menuHost => ShutdownTrace.traced("menu bar")(open(menuHost))),
              offscreenFrames = Some(
                OffscreenWarmUpFrames.forTarget(
                  host.view,
                  () => host.view.viewportSize,
                  () => displayState.snapshot
                )
              ),
              applyPointerShape = shape => IO(host.control.updatePointerShape(shape)),
              eventThread = Some(host.eventThread),
              framePresenting = host.framePresenting
            )

            installFileDrop >> logger.info(FileDialog.logLine(fileDialog)) >> WindowClipboards
              .resource(host.clipboard, host.primarySelection)(using logger)
              .use(clipboards =>
                AppRuntime.run(
                  systemClipboard = clipboards.system,
                  primarySelection = clipboards.primarySelection,
                  initialViewportSize = host.view.viewportSize,
                  checkResize = IO(host.control.doResizeIfNecessary()),
                  runtime = frontendRuntime,
                  appConfig = appConfig,
                  configNotice = Option((configNotice.toList ++ opened.notice).mkString(" ")).filter(_.nonEmpty),
                  recovery = startup.plan,
                  onQuitPersisted = watchdog.armHalt(windowState = host.shutdownState),
                  onFirstFrame = startup.markStarted >> host.control.reportFirstPaints(logger) >> announceFirstFrame >>
                    fontFamilies.rememberInBackground,
                  makeStateManager = Some((logger, scrollCounting) =>
                    com.serenity.state.manager.StateManager.apply(
                      logger,
                      policy = SessionManager.SessionPolicy.interactive,
                      wrapAhead = com.serenity.state.manager.WrapAhead.into,
                      scenePrefetch = caches =>
                        com.serenity.state.manager.ScenePrefetch
                          .into(caches.wrappedLines, caches.authoritativeScene, NextPageText.warmer(caches)),
                      sessionRootOverride = session.rootOverride,
                      endInputMethodComposition = IO(host.control.endInputMethodComposition()),
                      onFontConfigChanged = showFonts,
                      configPersistencePath = startup.plan.configPersistencePath(ConfigManager.defaultConfigPath),
                      projectTasksEnabled = !startup.plan.safeMode,
                      restarter = Some(startup.requestRestart),
                      uiPresetStore = startup.plan.uiPresetStore(session.rootOverride),
                      windowSizeProvider = IO.blocking(Some(host.control.currentPreferredWindowSize)),
                      onPreferredWindowSizeChanged = size => IO.blocking(host.control.resizeToPreferred(size)),
                      fileDialog = fileDialog,
                      urlOpener = host.urlOpener.getOrElse(com.serenity.io.ExternalBrowser.desktop),
                      scrollCounting = scrollCounting,
                      layoutMeasurerFor = SkiaTextMeasurer.forLayout,
                      sharedBackendCaches = sharedSlots,
                      sessionDecodes = sessionDecodes,
                      fullScreen = WindowFullScreen.of(host.control.requestFullScreen, host.control.isFullScreen),
                      frame = WindowFrame.of(host.control.minimizeWindow, host.control.toggleMaximizedWindow)
                    )
                  ),
                  awaitExternalQuit =
                    if launchOptions.endsItself then IO.race(host.control.awaitClose, smokeReady.get).void
                    else host.control.awaitClose,
                  hideWindow = IO(host.control.hide()),
                  registerResizeCallback = cb => host.control.setOnResize(cb),
                  registerFocusCallback = cb => host.control.setOnFocusChange(cb),
                  registerCloseCallback = cb => if !launchOptions.endsItself then host.control.setOnCloseRequested(cb),
                  openPath = launchOptions.openPath,
                  frontend = GuiFrontend,
                  forwardedOpens =
                    session.forwardedOpens.merge(drops.opened).evalTap(_ => IO(host.control.bringToFront())),
                  quitRequests = session.desktop.quitRequests,
                  fileOrFolderOpen = fileDialog.exists(_.supportsFileOrFolder),
                  fontFamilies = fontFamilies.catalogue
                )
              )
          }
        }
    yield ()
