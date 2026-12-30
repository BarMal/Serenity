package com.serenity.app

import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.config.{AppConfig, LaunchBehaviour}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.session.UnreadableSession
import com.serenity.state.manager.*
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.theme.config.AppThemeManager
import com.serenity.ui.theme.{DefaultThemeName, Theme}

object AppStartup:

  /** How long startup waits for the OS to say whether it is light, dark or high contrast before drawing the first
    * frame. The queries are a few short processes and normally answer in tens of milliseconds; a detector that has not
    * answered by now is treated as not having said, so the theme is the configured one and startup is not held.
    */
  val AppearanceDetectionBound: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.DurationInt(200).millis

  /** `recentFiles` must already be filtered to existing, readable files -- `createStartPage` does no filesystem access
    * of its own, so callers filter via `IO.blocking` before calling this. Delegates to [[StartupPageContent]] so the
    * same page can be rebuilt from the state layer (the "return to start page" command) without a package cycle.
    */
  def createStartPage(
    sessionExists: Boolean,
    recentFiles: List[Path] = Nil,
    configNotice: Option[String] = None,
    resumeIdentifier: Option[String] = None,
    fileOrFolderOpen: Boolean = false,
    recentFolders: List[Path] = Nil,
    resumeUnsaved: Int = 0
  ): StartupPage =
    StartupPageContent.createStartPage(
      sessionExists,
      recentFiles,
      configNotice,
      resumeIdentifier,
      fileOrFolderOpen,
      recentFolders,
      resumeUnsaved
    )

  def startPageState(
    sessionStartupInfo: SessionStartupInfo,
    theme: Theme,
    initialViewportSize: ViewportSize,
    appConfig: AppConfig = AppConfig.default,
    capabilities: FrontendCapabilities = FrontendCapabilities.gui,
    configNotice: Option[String] = None
  ): IO[AppState] =
    for
      sessionExists <- sessionStartupInfo.sessionExists
      summary       <- sessionStartupInfo.startPageSummary
      recentFiles = summary.fold(List.empty[Path])(_.recentFiles)
      readableRecentFiles <- IO.blocking(
        recentFiles.filter(path => Files.isRegularFile(path) && Files.isReadable(path))
      )
      existingRecentFolders <- IO.blocking(
        summary.fold(List.empty[Path])(_.recentFolders).filter(Files.isDirectory(_))
      )
      resumeIdentifier = summary.map(_.resumeIdentifier)
      startPage = createStartPage(
        sessionExists,
        readableRecentFiles,
        configNotice,
        resumeIdentifier,
        capabilities.opensFileOrFolder,
        existingRecentFolders,
        summary.fold(0)(_.unsavedCount)
      )
    yield
      val startPageSurfaceId = SurfaceId("surface-0")
      val base               = AppState.empty(appConfig)
      base.copy(
        persisted = base.persisted.copy(
          focus = Focus.Surface(startPageSurfaceId),
          theme = theme
        ),
        runtime = base.runtime.copy(
          uiSurfaces = List(
            UiSurface(
              id = startPageSurfaceId,
              content = SurfaceContent.StartPage(startPage),
              presentation = SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
            )
          ),
          viewportSize = Some(initialViewportSize),
          nextSurfaceId = SurfaceIdSupply(1),
          capabilities = capabilities
        )
      )

  def startupTheme(
    sessionStartupInfo: SessionStartupInfo,
    themeManager: AppThemeManager,
    fallbackThemeName: String = DefaultThemeName.Current
  ): IO[Theme] =
    for
      savedThemeName <- sessionStartupInfo.currentSessionThemeName
      theme          <- themeManager.initializeWithTheme(savedThemeName.getOrElse(fallbackThemeName))
    yield theme

  /** Sets an unreadable session aside before anything can save over it, whether or not a file was asked for, then tells
    * the user about it in a prompt. A notice also goes on the start page when there is one, and into a prompt when a
    * launch straight into a file means there is none.
    */
  def initializeState(
    stateManager: StateManager,
    sessionStartupInfo: SessionStartupInfo,
    theme: Theme,
    initialViewportSize: ViewportSize,
    appConfig: AppConfig = AppConfig.default,
    openPath: Option[Path] = None,
    capabilities: FrontendCapabilities = FrontendCapabilities.gui,
    configNotice: Option[String] = None,
    recovery: StartupRecovery.Plan = StartupRecovery.Plan.normal
  ): IO[AppState] =
    initialState(
      stateManager,
      sessionStartupInfo,
      theme,
      initialViewportSize,
      appConfig,
      openPath,
      capabilities,
      configNotice
    )
      .flatMap(state =>
        if recovery == StartupRecovery.Plan.normal then IO.pure(state)
        else stateManager.updateStateValidated(recovery.appliedTo) >> stateManager.getCurrentState
      )

  private def initialState(
    stateManager: StateManager,
    sessionStartupInfo: SessionStartupInfo,
    theme: Theme,
    initialViewportSize: ViewportSize,
    appConfig: AppConfig,
    openPath: Option[Path],
    capabilities: FrontendCapabilities,
    configNotice: Option[String]
  ): IO[AppState] =
    for
      unreadable  <- sessionStartupInfo.setAsideUnreadableSession
      themeNotice <- defaultThemeNotice(sessionStartupInfo, appConfig)
      upgradeNotice = Option(List(configNotice, themeNotice).flatten.mkString(" ")).filter(_.nonEmpty)
      launch <-
        if openPath.isDefined || unreadable.isDefined then IO.pure(LaunchPlan.ShowStartPage(None))
        else launchPlan(appConfig.launchBehaviour, sessionStartupInfo.lastSession)
      startPageNotice = Option((upgradeNotice.toList ++ unreadable.map(_.summary) ++ launch.notice).mkString(" "))
        .filter(_.nonEmpty)
      _ <- openPath.fold(
        startPageState(
          sessionStartupInfo,
          theme,
          initialViewportSize,
          appConfig,
          capabilities,
          startPageNotice
        ).flatMap(startState => stateManager.updateStateValidated(_ => startState)) >>
          IO.whenA(launch == LaunchPlan.RestoreLastSession)(sessionStartupInfo.openLastSession)
      )(openStraightInto(stateManager, _, theme, initialViewportSize, appConfig, capabilities))
      unseenNotice = upgradeNotice.filter(_ => openPath.isDefined)
      _     <- stateManager.updateStateValidated(withStartupPrompts(_, unreadable, unseenNotice))
      state <- stateManager.getCurrentState
    yield state

  /** Said until the session is next saved, which names its theme as a choice. Following the system decides the theme
    * instead, so there is nothing to say then.
    */
  private def defaultThemeNotice(sessionStartupInfo: SessionStartupInfo, appConfig: AppConfig): IO[Option[String]] =
    if appConfig.themeFollowConfig.followSystem then IO.none
    else
      sessionStartupInfo.startPageSummary.map(
        _.filter(_.movesToDefaultTheme)
          .as(
            "The default theme is now Harbour. To go back, pick dark under Theme in the settings, and set " +
              "theme.dark = dark for Toggle Theme to return to it."
          )
      )

  /** What a launch without a file opens to. The start page is always put up first, so the window is never empty; the
    * last session replaces it only when it loads and has documents open, and otherwise the start page says why.
    */
  private enum LaunchPlan(val notice: Option[String]):
    case ShowStartPage(reason: Option[String]) extends LaunchPlan(reason)
    case RestoreLastSession                    extends LaunchPlan(None)

  private def launchPlan(behaviour: LaunchBehaviour, lastSession: IO[Option[AppState]]): IO[LaunchPlan] =
    behaviour match
      case LaunchBehaviour.StartPage => IO.pure(LaunchPlan.ShowStartPage(None))
      case LaunchBehaviour.LastSession =>
        lastSession.attempt.map {
          case Right(Some(session)) if session.persisted.bufferOrder.nonEmpty => LaunchPlan.RestoreLastSession
          case Right(Some(_)) => LaunchPlan.ShowStartPage(Some("The last session had no open documents."))
          // No session: the start page already says "No previous session found".
          case Right(None) => LaunchPlan.ShowStartPage(None)
          case Left(error) =>
            val reason = Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
            LaunchPlan.ShowStartPage(Some(s"Couldn't open the last session: $reason"))
        }

  private def openStraightInto(
    stateManager: StateManager,
    path: Path,
    theme: Theme,
    initialViewportSize: ViewportSize,
    appConfig: AppConfig,
    capabilities: FrontendCapabilities
  ): IO[Unit] =
    stateManager.updateStateValidated { _ =>
      val base = AppState.empty(appConfig)
      base.copy(
        persisted = base.persisted.copy(theme = theme),
        runtime = base.runtime.copy(
          viewportSize = Some(initialViewportSize),
          capabilities = capabilities
        )
      )
    } >> stateManager.fileOpener.openFile(path)

  def withStartupPrompts(state: AppState, unreadable: Option[UnreadableSession], notice: Option[String]): AppState =
    val prompts =
      notice.map(ConfirmPrompt.startupNotice).toList ++
        unreadable.map(session => ConfirmPrompt.sessionNotRestored(session.describe, session.recoveredTexts))
    prompts.foldLeft(state)((current, prompt) => ModalStateReducer.show(Modal.Confirm(prompt), current).state)
