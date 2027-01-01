package com.serenity.state.manager

import java.nio.file.Path

import cats.effect.*
import cats.effect.std.Queue
import com.serenity.config.{AppConfig, PreferredWindowSize}
import com.serenity.io.{FileDialog, FileManager, LocalDocumentStorageProvider}
import com.serenity.lsp.{DocumentDelta, LspEffect}
import com.serenity.project.{ProjectTaskCommand, ProjectTaskResult, ProjectTaskRunner}
import com.serenity.rope.{Balance, Rope}
import com.serenity.session.{DiscardedCopies, SessionDecodes, SessionManager, SessionPersistence, VersionKeeper}
import com.serenity.spellcheck.DictionaryCache
import com.serenity.state.models.RestartMode
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.presets.UiPresetStore
import com.serenity.ui.theme.appearance.OsAppearanceDetector
import com.serenity.ui.theme.config.AppThemeManager
import fs2.Stream
import org.typelevel.log4cats.Logger

/** Non-blocking, coalescing hand-off from editor state changes to the LSP runtime -- the LSP lane of #1697. It is
  * already the lane's shape, so it is not routed through `EffectLanes`: one FIFO drained by `LspManager`'s single
  * consumer keeps every server's notifications and requests in the order they were enqueued, and results come back
  * through `applyEvent` on the dispatcher. An edit coalesces into a change still queued for its document only when
  * nothing else for that document was queued after it, so coalescing never moves an edit ahead of a request, a close or
  * a reopen.
  */
final private[manager] class LspEffectQueue private (
    queue: Queue[IO, LspEffectQueue.Entry],
    pendingChanges: Ref[IO, LspEffectQueue.PendingChanges],
    documentVersions: Ref[IO, Map[String, Int]]
):

  import LspEffectQueue.*

  def enqueue(effect: LspEffect): IO[Unit] =
    effect match
      case LspEffect.FileChanged(uri, languageId, text, _, delta) => enqueueDocumentChange(uri, languageId, text, delta)
      case LspEffect.ReleaseAll =>
        pendingChanges.update(_.closedForAll) >> queue.offer(Entry.Immediate(LspEffect.ReleaseAll))
      case other =>
        pendingChanges.update(pending => other.documentUri.fold(pending)(pending.closedFor)) >>
          queue.offer(Entry.Immediate(other))

  def enqueueDocumentChange(
    uri: String,
    languageId: com.serenity.lsp.config.LanguageId,
    text: Rope,
    delta: Option[DocumentDelta] = None
  ): IO[Unit] =
    pendingChanges.modify { pending =>
      pending.open.get(uri) match
        case Some(token) =>
          val joined = PendingChange(languageId, text, pending.texts.get(token).flatMap(_.joinedWith(delta)))
          (pending.copy(texts = pending.texts.updated(token, joined)), IO.unit)
        case None =>
          val token  = pending.nextToken
          val change = PendingChange(languageId, text, delta)
          (
            PendingChanges(token + 1, pending.open.updated(uri, token), pending.texts.updated(token, change)),
            queue.offer(Entry.Change(uri, token))
          )
    }.flatten

  def stream: Stream[IO, LspEffect] =
    Stream.repeatEval(take)

  private def take: IO[LspEffect] =
    takeLive.flatMap(_.fold(take)(IO.pure))

  /** Dequeues one entry and settles its bookkeeping as one step: a cancel landing between the two would leave `open`
    * naming a change no longer queued, so every later edit to that document would join it and never be sent. `None` is
    * a change already superseded; the retry happens outside the mask so the next wait stays cancelable.
    */
  private def takeLive: IO[Option[LspEffect]] =
    IO.uncancelable { poll =>
      poll(queue.take).flatMap[Option[LspEffect]] {
        case Entry.Immediate(opened @ LspEffect.FileOpened(uri, _, _)) =>
          documentVersions.update(_ + (uri -> 1)).as(Some(opened))
        case Entry.Immediate(closed @ LspEffect.FileClosed(uri, _)) =>
          documentVersions.update(_ - uri).as(Some(closed))
        case Entry.Immediate(LspEffect.ReleaseAll) =>
          documentVersions.set(Map.empty).as(Some(LspEffect.ReleaseAll))
        case Entry.Immediate(effect) =>
          IO.pure(Some(effect))
        case Entry.Change(uri, token) =>
          pendingChanges
            .modify(pending => (pending.taken(uri, token), pending.texts.get(token)))
            .flatMap {
              case Some(PendingChange(languageId, text, delta)) =>
                documentVersions.modify { versions =>
                  val version = versions.getOrElse(uri, 1) + 1
                  (versions.updated(uri, version), Some(LspEffect.FileChanged(uri, languageId, text, version, delta)))
                }
              case None =>
                IO.none
            }
      }
    }

private[manager] object LspEffectQueue:

  private enum Entry:
    case Immediate(effect: LspEffect)
    case Change(uri: String, token: Long)

  /** `delta` takes the text the server last saw to `text`; a change that coalesces into this one extends it, and one
    * that cannot say what it did drops it, so the receiver compares texts instead.
    */
  final private case class PendingChange(
      languageId: com.serenity.lsp.config.LanguageId,
      text: Rope,
      delta: Option[DocumentDelta]
  ):

    def joinedWith(next: Option[DocumentDelta]): Option[DocumentDelta] =
      for
        earlier <- delta
        later   <- next
        both    <- earlier.andThen(later)
      yield both

  /** Queued changes' latest text by token; `open` names, per document, the queued change a new edit may still join. */
  final private case class PendingChanges(nextToken: Long, open: Map[String, Long], texts: Map[Long, PendingChange]):
    def closedFor(uri: String): PendingChanges = copy(open = open - uri)

    def closedForAll: PendingChanges = copy(open = Map.empty)

    def taken(uri: String, token: Long): PendingChanges =
      copy(open = if open.get(uri).contains(token) then open - uri else open, texts = texts - token)

  def create: IO[LspEffectQueue] =
    for
      queue            <- Queue.unbounded[IO, Entry]
      pendingChanges   <- Ref.of[IO, PendingChanges](PendingChanges(0L, Map.empty, Map.empty))
      documentVersions <- Ref.of[IO, Map[String, Int]](Map.empty)
    yield new LspEffectQueue(queue, pendingChanges, documentVersions)

/** Runs a project task, handing each piece of its output to the callback as it arrives. */
private[manager] type ProjectTaskLauncher = (ProjectTaskCommand, String => IO[Unit]) => IO[ProjectTaskResult]

final private[manager] case class StateManagerRuntime(
    modelRef: Ref[IO, Model],
    themeNamesRef: Ref[IO, List[String]],
    quitSignal: Deferred[IO, Unit],
    logger: Logger[IO],
    policy: SessionManager.SessionPolicy,
    themeManager: AppThemeManager,
    lspQueue: LspEffectQueue,
    mouseTargetCacheRef: Ref[IO, Option[MouseTargetCache]],
    onFontConfigChanged: FontConfig => IO[Unit],
    endInputMethodComposition: IO[Unit],
    configPersistencePath: Option[Path],
    uiPresetStore: UiPresetStore,
    windowSizeProvider: IO[Option[PreferredWindowSize]],
    onPreferredWindowSizeChanged: PreferredWindowSize => IO[Unit],
    fileDialog: Option[FileDialog],
    runProjectTask: ProjectTaskLauncher,
    fileManager: FileManager,
    sessionManager: SessionManager,
    sessionPersistence: SessionPersistence,
    discardedCopies: DiscardedCopies,
    renderCaches: RenderCaches,
    versionKeeper: VersionKeeper = VersionKeeper.disabled,
    restarter: Option[RestartMode => IO[Unit]] = None,
    dictionaryCache: DictionaryCache = DictionaryCache(),
    appearanceDetector: OsAppearanceDetector = OsAppearanceDetector.system,
    configOnDisk: Option[AppConfig] = None,
    urlOpener: com.serenity.io.ExternalBrowser.Opener = com.serenity.io.ExternalBrowser.desktop,
    windowFullScreen: WindowFullScreen = WindowFullScreen.none,
    windowFrame: WindowFrame = WindowFrame.none,
    delayClock: com.serenity.state.effects.DelayClock = com.serenity.state.effects.DelayClock.real,
    keyClock: IO[scala.concurrent.duration.FiniteDuration] = IO.monotonic
)

private[manager] object StateManagerRuntime:

  val ProjectTasksDisabledMessage: String = "Project tasks are turned off in safe mode."

  def create(
    modelRef: Ref[IO, Model],
    themeNamesRef: Ref[IO, List[String]],
    quitSignal: Deferred[IO, Unit],
    logger: Logger[IO],
    policy: SessionManager.SessionPolicy,
    sessionRootOverride: Option[Path],
    themeManager: AppThemeManager,
    lspQueue: LspEffectQueue,
    mouseTargetCacheRef: Ref[IO, Option[MouseTargetCache]],
    onFontConfigChanged: FontConfig => IO[Unit],
    endInputMethodComposition: IO[Unit] = IO.unit,
    configPersistencePath: Option[Path],
    uiPresetStore: UiPresetStore,
    windowSizeProvider: IO[Option[PreferredWindowSize]],
    onPreferredWindowSizeChanged: PreferredWindowSize => IO[Unit],
    fileDialog: Option[FileDialog],
    renderCaches: RenderCaches = RenderCaches.create(),
    projectTasksEnabled: Boolean = true,
    restarter: Option[RestartMode => IO[Unit]] = None,
    dictionaryCache: DictionaryCache = DictionaryCache(),
    appearanceDetector: OsAppearanceDetector = OsAppearanceDetector.system,
    configOnDisk: Option[AppConfig] = None,
    sessionDecodes: SessionDecodes = SessionDecodes(),
    urlOpener: com.serenity.io.ExternalBrowser.Opener = com.serenity.io.ExternalBrowser.desktop,
    windowFullScreen: WindowFullScreen = WindowFullScreen.none,
    windowFrame: WindowFrame = WindowFrame.none,
    versionKeeper: VersionKeeper = VersionKeeper.disabled,
    delayClock: com.serenity.state.effects.DelayClock = com.serenity.state.effects.DelayClock.real,
    keyClock: IO[scala.concurrent.duration.FiniteDuration] = IO.monotonic
  )(using Balance): StateManagerRuntime =
    val sessionManager = sessionRootOverride
      .map(root => SessionManager.create(root, themeManager, logger, policy, sessionDecodes))
      .getOrElse(SessionManager.create(themeManager, logger, policy, sessionDecodes))
    val sessionRoot = sessionRootOverride.getOrElse(SessionManager.defaultSessionRoot())
    StateManagerRuntime(
      modelRef = modelRef,
      themeNamesRef = themeNamesRef,
      quitSignal = quitSignal,
      logger = logger,
      policy = policy,
      themeManager = themeManager,
      lspQueue = lspQueue,
      mouseTargetCacheRef = mouseTargetCacheRef,
      onFontConfigChanged = onFontConfigChanged,
      endInputMethodComposition = endInputMethodComposition,
      configPersistencePath = configPersistencePath,
      uiPresetStore = uiPresetStore,
      windowSizeProvider = windowSizeProvider,
      onPreferredWindowSizeChanged = onPreferredWindowSizeChanged,
      fileDialog = fileDialog,
      runProjectTask =
        if projectTasksEnabled then (command, onOutput) => ProjectTaskRunner.runStreaming(command)(onOutput)
        else (_, _) => IO.raiseError(new IllegalStateException(ProjectTasksDisabledMessage)),
      fileManager = new FileManager(LocalDocumentStorageProvider(), versionKeeper.saved, versionKeeper.opened),
      sessionManager = sessionManager,
      sessionPersistence = new SessionPersistence(sessionManager, policy),
      discardedCopies = DiscardedCopies.create(sessionRoot.resolve(DiscardedCopies.DirectoryName), logger),
      renderCaches = renderCaches,
      versionKeeper = versionKeeper,
      restarter = restarter,
      dictionaryCache = dictionaryCache,
      appearanceDetector = appearanceDetector,
      configOnDisk = configOnDisk,
      urlOpener = urlOpener,
      windowFullScreen = windowFullScreen,
      windowFrame = windowFrame,
      delayClock = delayClock,
      keyClock = keyClock
    )
