package com.serenity.state.manager

import java.nio.file.Path

import cats.effect.IO
import cats.syntax.foldable.*
import com.serenity.state.models.*

final private[manager] class StateManagerFileFacade(
    currentState: IO[AppState],
    commitValidated: (AppState => AppState) => IO[Unit],
    loadFile: Path => IO[Unit],
    save: BufferId => IO[Unit],
    saveAs: (BufferId, Path) => IO[Unit]
):

  def setBufferFilePath(bufferId: BufferId, filePath: Path): IO[Unit] =
    commitValidated { state =>
      state.persisted.buffers.get(bufferId) match
        case Some(buffer) =>
          state.copy(persisted =
            state.persisted.copy(buffers =
              state.persisted.buffers + (bufferId -> buffer.copy(document =
                buffer.document.copy(filePath = Some(filePath))
              ))
            )
          )
        case None =>
          state
    }

  def openFile(filePath: Path): IO[Unit] =
    loadFile(filePath)

  def saveBuffer(bufferId: BufferId): IO[Unit] =
    save(bufferId)

  def saveBufferAs(bufferId: BufferId, filePath: Path): IO[Unit] =
    saveAs(bufferId, filePath)

  def markBufferSaved(bufferId: BufferId): IO[Unit] =
    commitValidated { state =>
      state.persisted.buffers.get(bufferId) match
        case Some(buffer) =>
          state.copy(persisted =
            state.persisted.copy(buffers =
              state.persisted.buffers + (bufferId -> buffer.copy(document = buffer.document.markedSaved))
            )
          )
        case None =>
          state
    }

  def checkUnsavedChanges(bufferId: Option[BufferId]): IO[Boolean] =
    currentState.map { state =>
      bufferId match
        case Some(id) => state.persisted.buffers.get(id).exists(_.hasUnsavedChanges)
        case None     => state.persisted.buffers.values.exists(_.hasUnsavedChanges)
    }

  def getRecentFiles: IO[List[Path]] =
    currentState.map(_.persisted.recentFiles)

final private[manager] class StateManagerFileCapability(
    currentState: IO[AppState],
    commitValidated: (AppState => AppState) => IO[Unit],
    effects: StateManagerEffectHandlers,
    dispatch: IO[Unit] => IO[Unit],
    openFileAndWait: Path => IO[Unit],
    // #1691: the primary invalidation path is `AppRuntime.externalChangeWatchLoop` watching
    // `dictionaryWatchDirectories` in real time and calling `refreshDictionaryFingerprints` when something under them
    // changes; wiring the same effect into window focus-gain here is a cheap backstop for a change the watcher wasn't
    // running for or whose poll window missed, rather than a per-keystroke filesystem stat either way.
    refreshDictionaryFingerprints: IO[Unit],
    dictionaryWatchDirectories: IO[Set[Path]],
    explorerWatchDirectories: IO[Set[Path]],
    markExplorerDirectoriesStale: Set[Path] => IO[Unit],
    configWatch: Option[ConfigFileWatch],
    autoSave: StateManagerAutoSave
):

  // The disk read runs here, off the dispatcher; the decision re-reads state on it, after any in-flight save has
  // recorded its revision -- otherwise that save's own write looks like an external change (#1564).
  private def resolveOnDispatcher(observation: IO[Option[ExternalRevisionObservation]]): IO[Unit] =
    observation.flatMap(_.traverse_(observed => dispatch(effects.resolveExternalRevisionEffect(observed))))

  private lazy val fileFacade = new StateManagerFileFacade(
    currentState,
    commitValidated,
    openFileAndWait,
    effects.saveBufferEffect,
    effects.saveBufferAsEffect
  )

  private def openFile(filePath: Path): IO[Unit] =
    fileFacade.openFile(filePath)

  /** On the dispatcher, as a save a key or command asks for is (#3240): it commits its result where it runs. */
  private def saveBuffer(bufferId: BufferId): IO[Unit] =
    dispatch(fileFacade.saveBuffer(bufferId))

  private def saveBufferAs(bufferId: BufferId, filePath: Path): IO[Unit] =
    dispatch(fileFacade.saveBufferAs(bufferId, filePath))

  val fileOpener: FileOpener =
    FileOpener(openFile = openFile, openFolder = folder => dispatch(effects.openFolderAsProjectRoot(folder)))

  val fileService: FileService = FileService(
    saveBuffer = saveBuffer,
    saveBufferAs = saveBufferAs,
    checkExternalChangesOnFocus =
      resolveOnDispatcher(effects.observeFocusedExternalRevisionEffect) >> refreshDictionaryFingerprints,
    openBufferPaths = effects.openBufferPathsEffect,
    checkBufferForExternalChanges = bufferId => resolveOnDispatcher(effects.observeExternalRevisionEffect(bufferId)),
    dictionaryWatchDirectories = dictionaryWatchDirectories,
    refreshDictionaryFingerprints = refreshDictionaryFingerprints,
    explorerWatchDirectories = explorerWatchDirectories,
    markExplorerDirectoriesStale = markExplorerDirectoriesStale,
    configWatch = configWatch,
    autoSaveOnWindowFocusLost = autoSave.saveOnWindowFocusLost
  )
