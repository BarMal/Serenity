package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.*
import java.util.UUID

import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.jdk.CollectionConverters.*
import scala.util.Try

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.serenity.io.{AtomicFileWriter, FileManager, FileStamp, LocalDocumentStorageProvider}
import com.serenity.state.models.AppState
import com.serenity.ui.theme.config.AppThemeManager
import org.typelevel.log4cats.Logger

/** Manages session persistence - saving and loading workspace state.
  */
class SessionManager(
    sessionRoot: Path,
    themeManager: AppThemeManager,
    logger: Logger[IO],
    policy: SessionManager.SessionPolicy = SessionManager.SessionPolicy(),
    clock: IO[FiniteDuration] = IO.realTime,
    attributes: FileStamp.Attributes = FileStamp.filesystem,
    decodes: SessionDecodes = SessionDecodes()
):

  private val indexFile: Path         = sessionRoot.resolve(SessionManager.IndexFileName)
  private val pendingFile: Path       = sessionRoot.resolve(SessionManager.PendingFileName)
  private val sessionsDirectory: Path = sessionRoot.resolve(SessionManager.SessionsDirectoryName)
  private val defaultSessionId        = SessionId("current")
  private val defaultSessionName      = "Last Session"
  private val defaultSessionFileName  = "session.json"

  private val sessionsRootAbsolute = sessionsDirectory.toAbsolutePath.normalize

  private val stateEncoder = new SessionStateEncoder

  private def restoreFiles(using com.serenity.rope.Balance): FileManager =
    FileManager(LocalDocumentStorageProvider(clock = clock, attributes = attributes))

  private val journal = new SessionWriteJournal(pendingFile, indexFile, safeSessionPath, logger)

  private val contentStore = new SessionContentStore(
    sessionFileName => safeSessionPath(SessionContentStore.directoryName(sessionFileName)),
    logger
  )

  // The index as this manager last wrote or read it, keyed by the stamp the file had then (#1912).
  private val indexCache: Ref[IO, Option[(FileStamp, SessionIndex)]] = Ref.unsafe(None)

  // What the last save of the current session left on disk. A later save of the same state against the same files has
  // nothing to write, and finding that out costs a few stats rather than encoding the whole session (#2064).
  private val lastSaved: Ref[IO, Option[SessionManager.SavedSession]] = Ref.unsafe(None)

  /** Save the current app state to the current session, creating one if needed.
    */
  def saveSession(appState: AppState): IO[Unit] =
    saveSession(appState, policy.persistUnsavedBuffers)

  /** Save the current app state to the current session with an explicit unsaved-content persistence mode.
    */
  def saveSession(appState: AppState, persistUnsavedBuffers: Boolean): IO[Unit] =
    for
      now   <- currentTimeMillis()
      index <- readIndex()
      sessionId = index.currentSessionId.getOrElse(defaultSessionId)
      metadata = index.sessions
        .find(_.id == sessionId)
        .getOrElse(
          SessionMetadata(
            id = defaultSessionId,
            displayName = defaultSessionName,
            sessionFileName = defaultSessionFileName,
            createdAtEpochMillis = now,
            updatedAtEpochMillis = now
          )
        )
      canonicalMetadata = metadata.copy(sessionFileName = canonicalSessionFileName(sessionId))
      updatedMetadata   = canonicalMetadata.copy(updatedAtEpochMillis = now)
      updatedIndex      = upsertSession(index, updatedMetadata).copy(currentSessionId = Some(updatedMetadata.id))
      state     <- stagedState(canonicalMetadata.sessionFileName, appState, persistUnsavedBuffers)
      unchanged <- isUnchanged(canonicalMetadata.sessionFileName, index, state)
      _ <-
        if unchanged then IO.unit
        else
          setAsideIfNewer(canonicalMetadata.sessionFileName, onlyIfChangedSinceLastSave = true) >>
            commitCurrent(canonicalMetadata.sessionFileName, state, updatedIndex)
      _ <- contentStore.prune(canonicalMetadata.sessionFileName, state)
      _ <- logger.debug(s"[SESSION] Session saved successfully (${updatedMetadata.displayName})")
    yield ()

  /** Save the current app state as a named session and make it current.
    */
  def saveSessionAs(displayName: String, appState: AppState): IO[SessionId] =
    for
      now <- currentTimeMillis()
      sessionId = SessionId(UUID.randomUUID().toString)
      metadata = SessionMetadata(
        id = sessionId,
        displayName = displayName,
        sessionFileName = canonicalSessionFileName(sessionId),
        createdAtEpochMillis = now,
        updatedAtEpochMillis = now,
        lastOpenedAtEpochMillis = Some(now)
      )
      index <- readIndex()
      withNew            = upsertSession(index, metadata)
      (pruned, toDelete) = pruneHistory(withNew)
      updatedIndex       = pruned.copy(currentSessionId = Some(sessionId))
      state <- stagedState(metadata.sessionFileName, appState, policy.persistUnsavedBuffers)
      _     <- toDelete.traverse_(setAsideIfNewer(_, onlyIfChangedSinceLastSave = false))
      _ <- commitTransaction(
        writes = Map(metadata.sessionFileName -> stateEncoder.compact(state)),
        deletes = toDelete,
        index = updatedIndex
      )
      _ <- contentStore.prune(metadata.sessionFileName, state)
      _ <- toDelete.traverse_(contentStore.delete)
      _ <- logger.info(s"[SESSION] Named session saved (${metadata.displayName})")
    yield sessionId

  /** Load the current session, if one exists.
    */
  def loadSession()(using com.serenity.rope.Balance): IO[Option[AppState]] =
    readIndex().flatMap {
      _.currentSessionId match
        case Some(sessionId) => loadSession(sessionId)
        case None =>
          logger.debug("[SESSION] No current session selected").as(None)
    }

  /** Load a session by id and mark it current.
    */
  def loadSession(sessionId: SessionId)(using com.serenity.rope.Balance): IO[Option[AppState]] =
    readIndex().flatMap { index =>
      index.sessions.find(_.id == sessionId) match
        case Some(metadata) =>
          loadSessionFile(metadata.sessionFileName).flatTap {
            case Some(_) =>
              currentTimeMillis().flatMap { now =>
                val touched = metadata.copy(
                  updatedAtEpochMillis = math.max(metadata.updatedAtEpochMillis, now),
                  lastOpenedAtEpochMillis = Some(now)
                )
                writeIndex(upsertSession(index, touched).copy(currentSessionId = Some(sessionId)))
              }
            case None =>
              IO.unit
          }
        case None =>
          logger.debug(s"[SESSION] No session metadata found for ${sessionId.value}").as(None)
    }

  /** List saved sessions in index order.
    */
  def listSessions(): IO[List[SessionMetadata]] =
    readIndex().map(_.sessions)

  /** Rename a saved session.
    */
  def renameSession(sessionId: SessionId, newDisplayName: String): IO[Unit] =
    for
      now   <- currentTimeMillis()
      index <- readIndex()
      updatedIndex = index.rename(sessionId, newDisplayName, now)
      _ <- writeIndex(updatedIndex)
      _ <- logger.info(s"[SESSION] Session renamed to '$newDisplayName'")
    yield ()

  /** Delete a saved session by id.
    */
  def deleteSession(sessionId: SessionId): IO[Unit] =
    for
      index <- readIndex()
      sessionFileNames = index.sessions.filter(_.id == sessionId).map(_.sessionFileName)
      _ <- commitTransaction(
        writes = Map.empty,
        deletes = sessionFileNames,
        index = index.remove(sessionId)
      )
      _ <- sessionFileNames.traverse_(contentStore.delete)
      _ <- logger.info(s"[SESSION] Session deleted (${sessionId.value})")
    yield ()

  /** Check if the current session exists.
    */
  def sessionExists: IO[Boolean] =
    readIndex().flatMap { index =>
      val sessionFileName = index.currentSessionId
        .flatMap(sessionId => index.sessions.find(_.id == sessionId))
        .map(_.sessionFileName)
      IO.blocking(sessionFileName.flatMap(safeSessionPath)).flatMap {
        case Some(path) => IO.blocking(Files.exists(path))
        case None       => IO.pure(false)
      }
    }

  /** Read the current session's saved theme name without restoring the full session.
    */
  def currentSessionThemeName: IO[Option[String]] =
    readIndex().flatMap { index =>
      val sessionFileName = index.currentSessionId
        .flatMap(sessionId => index.sessions.find(_.id == sessionId))
        .map(_.sessionFileName)
      IO.blocking(sessionFileName.flatMap(safeSessionPath)).flatMap {
        case Some(path) =>
          IO.blocking(Files.exists(path)).flatMap {
            case false => IO.pure(None)
            case true =>
              decodes
                .decoded(path)
                .map(sessionState => Some(sessionState.themeName))
                .handleErrorWith(error =>
                  logger.warn(error)(s"[SESSION] Failed to read current session theme from $path").as(None)
                )
          }
        case None => IO.pure(None)
      }
    }

  /** Delete the current session.
    */
  def clearSession(): IO[Unit] =
    readIndex().flatMap {
      _.currentSessionId match
        case Some(sessionId) => deleteSession(sessionId)
        case None            => logger.info("[SESSION] No current session to clear")
    }

  private def loadSessionFile(sessionFileName: String)(using com.serenity.rope.Balance): IO[Option[AppState]] =
    IO.blocking(safeSessionPath(sessionFileName)).flatMap {
      case None => IO.pure(None)
      case Some(sessionFile) =>
        IO.blocking(Files.exists(sessionFile))
          .flatMap {
            case false => logger.debug(s"[SESSION] No session file found at $sessionFile").as(None)
            case true =>
              for
                _            <- logger.debug(s"[SESSION] Loading session from $sessionFile")
                decoded      <- decodes.decoded(sessionFile)
                sessionState <- contentStore.internalise(sessionFileName, decoded)
                theme <- themeManager
                  .initializeWithTheme(sessionState.themeName)
                  .handleErrorWith(_ =>
                    logger.warn(s"[SESSION] Theme '${sessionState.themeName}' not found, using default") >>
                      themeManager.initializeWithTheme("dark")
                  )
                restored <- SessionState.toAppStateIO(sessionState, theme, restoreFiles)
                _ <- logger.info(s"[SESSION] Session loaded successfully with ${sessionState.buffers.size} buffers")
              yield Some(restored)
          }
          .handleErrorWith(recoverFailedSessionFile(sessionFile, _))
    }

  private def recoverFailedSessionFile(sessionFile: Path, error: Throwable): IO[Option[AppState]] =
    setAside(sessionFile, error).as(None)

  /** Moves the current session aside, unchanged, when it can no longer be decoded -- before anything can save over it
    * -- and reports where it went so startup can tell the user (#2022).
    */
  def setAsideUnreadableCurrentSession(): IO[Option[UnreadableSession]] =
    readIndex().flatMap { index =>
      val sessionFileName = index.currentSessionId.flatMap(id => index.sessions.find(_.id == id)).map(_.sessionFileName)
      IO.blocking(sessionFileName.flatMap(safeSessionPath).filter(Files.exists(_))).flatMap {
        case None => IO.none
        case Some(path) =>
          decodes
            .decoded(path)
            .as(Option.empty[UnreadableSession])
            .handleErrorWith(setAside(path, _))
      }
    }

  /** A save or history prune about to replace or delete a session file written by a newer build keeps it instead, as
    * startup would have (#2037): this build could not read it, and a newer one still can. A file this manager wrote
    * itself, and has not seen change, is not read again.
    */
  private def setAsideIfNewer(sessionFileName: String, onlyIfChangedSinceLastSave: Boolean): IO[Unit] =
    IO.blocking(safeSessionPath(sessionFileName)).flatMap {
      case None => IO.unit
      case Some(path) =>
        for
          lastStamp <- lastSaved.get.map(_.filter(_.sessionFileName == sessionFileName).map(_.sessionFileStamp))
          stamp     <- IO.blocking(FileStamp.read(path))
          untouched = onlyIfChangedSinceLastSave && stamp == lastStamp
          newer <- if untouched || stamp.isEmpty then IO.pure(false) else SessionSetAside.isNewerSchema(path)
          _     <- if newer then setAside(path, SessionSetAside.NewerSchemaFile).void else IO.unit
        yield ()
    }

  private def setAside(sessionFile: Path, error: Throwable): IO[Option[UnreadableSession]] =
    currentTimeMillis()
      .flatMap(SessionSetAside.setAside(sessionFile, _, logger))
      .flatTap(kept =>
        logger.error(error)(s"[SESSION] Could not restore $sessionFile; ${kept.fold("it was gone")(_.summary)}")
      )
      .handleErrorWith(moveError =>
        logger.error(moveError)(s"[SESSION] Could not move unreadable session file $sessionFile aside") >>
          logger.error(error)(s"[SESSION] Could not restore $sessionFile").as(None)
      )

  /** Served from memory while the index file's stamp is the one this manager last saw (#1912). */
  private def readIndex(): IO[SessionIndex] =
    journal.recover >> IO.blocking(Files.exists(indexFile)).flatMap {
      case false => IO.pure(SessionIndex.empty)
      case true =>
        for
          stamp  <- FileStamp.observe(indexFile, clock, attributes)
          cached <- indexCache.get
          index <- (stamp, cached) match
            case (Some(current), Some((cachedStamp, cachedIndex))) if current.stamp == cachedStamp =>
              IO.pure(cachedIndex)
            case _ =>
              readUtf8(indexFile)
                .flatMap(jsonString => IO.fromEither(_root_.io.circe.parser.decode[SessionIndex](jsonString)))
                .flatMap(sanitizeIndex)
                .flatTap(cache(stamp, _))
                .handleErrorWith(error => recoverCorruptIndex(error))
        yield index
    }

  private def remember(index: SessionIndex): IO[Unit] =
    FileStamp.observe(indexFile, clock, attributes).flatMap(cache(_, index))

  // The stamp is taken before the read, and kept only when it can vouch for the content: see
  // FileStamp.vouchesForContent.
  private def cache(stamp: Option[FileStamp.Observed], index: SessionIndex): IO[Unit] =
    indexCache.set(stamp.filter(_.vouches).map(_.stamp -> index))

  private def sanitizeIndex(index: SessionIndex): IO[SessionIndex] =
    index.sessions
      .traverse { metadata =>
        IO.blocking(safeSessionPath(metadata.sessionFileName)).flatMap {
          case Some(_) => IO.pure(Some(metadata))
          case None =>
            logger.error(
              s"[SESSION] Ignoring unsafe session path '${metadata.sessionFileName}' for ${metadata.id.value}"
            ) >>
              IO.pure(None)
        }
      }
      .map { sessions =>
        val safeSessions = sessions.flatten
        index.copy(
          sessions = safeSessions,
          currentSessionId = index.currentSessionId.filter(id => safeSessions.exists(_.id == id))
        )
      }

  private def recoverCorruptIndex(error: Throwable): IO[SessionIndex] =
    quarantineIndexFile.attempt.flatMap {
      case Right(Some(quarantineFile)) =>
        logger.error(error)(s"[SESSION] Failed to read session index at $indexFile; copied to $quarantineFile") >>
          recoverIndexFromSessionFiles
      case Right(None) =>
        logger.error(error)(s"[SESSION] Failed to read session index at $indexFile; no file was available to copy") >>
          recoverIndexFromSessionFiles
      case Left(quarantineError) =>
        logger.error(quarantineError)(s"[SESSION] Failed to copy corrupt session index at $indexFile") >>
          logger.error(error)(s"[SESSION] Failed to read session index at $indexFile") >>
          recoverIndexFromSessionFiles
    }

  private def quarantineIndexFile: IO[Option[Path]] =
    IO.blocking(Files.exists(indexFile)).flatMap {
      case false => IO.pure(None)
      case true =>
        currentTimeMillis().flatMap { now =>
          val quarantineFile = indexFile.resolveSibling(s"${indexFile.getFileName}.corrupt-$now")
          IO.blocking(Files.copy(indexFile, quarantineFile, StandardCopyOption.REPLACE_EXISTING))
            .as(Some(quarantineFile))
        }
    }

  private def recoverIndexFromSessionFiles: IO[SessionIndex] =
    IO.blocking {
      val recovered: List[SessionMetadata] =
        if !Files.isDirectory(sessionsDirectory) || Files.isSymbolicLink(sessionsRootAbsolute) then Nil
        else
          val stream = Files.list(sessionsDirectory)
          try
            stream
              .iterator()
              .asScala
              .filter(path => Files.isRegularFile(path) && path.getFileName.toString.endsWith(".json"))
              .flatMap(path => recoveredMetadata(path))
              .toList
          finally stream.close()
      recovered
    }.map { (metadata: List[SessionMetadata]) =>
      SessionIndex(
        sessions = metadata.sortBy(_.sessionFileName),
        currentSessionId = Option.when(metadata.exists(_.id == defaultSessionId))(defaultSessionId)
      )
    }

  private def recoveredMetadata(path: Path): Option[SessionMetadata] =
    val fileName = path.getFileName.toString
    val id = if fileName == defaultSessionFileName then defaultSessionId else SessionId(fileName.stripSuffix(".json"))
    safeSessionPath(fileName).flatMap { _ =>
      Option(Try(Files.getLastModifiedTime(path).toMillis).getOrElse(0L)).map { updatedAt =>
        SessionMetadata(id, id.value, fileName, updatedAt, updatedAt)
      }
    }

  private def writeIndex(index: SessionIndex): IO[Unit] =
    writeUtf8(indexFile, SessionWriteJournal.compact(index)) >> remember(index)

  // The content files land before the session file that names them is committed, so a crash in between leaves the
  // previous session file naming files that still exist.
  private def stagedState(
    sessionFileName: String,
    appState: AppState,
    persistUnsavedBuffers: Boolean
  ): IO[SessionState] =
    contentStore.externalise(sessionFileName, SessionState.snapshot(appState, persistUnsavedBuffers))

  // Both files are checked as well as the state: a session file or index changed or removed since this manager wrote
  // them is rewritten, however equal the state.
  private def isUnchanged(sessionFileName: String, index: SessionIndex, state: SessionState): IO[Boolean] =
    lastSaved.get.flatMap {
      case Some(saved) if saved.matches(sessionFileName, index, state) =>
        IO.blocking(safeSessionPath(sessionFileName).flatMap(FileStamp.read(_, attributes)))
          .map(_ == Some(saved.sessionFileStamp))
      case _ => IO.pure(false)
    }

  private def commitCurrent(sessionFileName: String, state: SessionState, index: SessionIndex): IO[Unit] =
    commitTransaction(Map(sessionFileName -> stateEncoder.compact(state)), Nil, index) >>
      clock.flatMap(observedAt =>
        IO.blocking(safeSessionPath(sessionFileName).flatMap(FileStamp.read(_, attributes))).flatMap { stamp =>
          lastSaved.set(
            stamp
              .filter(FileStamp.vouchesForContent(_, observedAt.toNanos))
              .map(SessionManager.SavedSession(sessionFileName, index, state, _))
          )
        }
      )

  private def commitTransaction(writes: Map[String, String], deletes: List[String], index: SessionIndex): IO[Unit] =
    journal.commit(writes, deletes, SessionWriteJournal.compact(index)) >> remember(index)

  private def writeUtf8(path: Path, value: String): IO[Unit] =
    AtomicFileWriter.writeString(path, value)

  private def readUtf8(path: Path): IO[String] =
    IO.blocking(new String(Files.readAllBytes(path), StandardCharsets.UTF_8))

  private def canonicalSessionFileName(sessionId: SessionId): String =
    if sessionId == defaultSessionId then defaultSessionFileName else s"${sessionId.value}.json"

  private def safeSessionPath(sessionFileName: String): Option[Path] =
    SessionManager.safeSessionPath(sessionsRootAbsolute, sessionFileName)

  private def upsertSession(index: SessionIndex, metadata: SessionMetadata): SessionIndex =
    val updatedSessions =
      index.sessions.filterNot(_.id == metadata.id) :+ metadata

    index.copy(sessions = updatedSessions)

  /** Which sessions history should drop over `maxSessionHistory`, and the index with them removed.
    *
    * Pure so the caller can fold the result into the same [[commitTransaction]] as the session-file write it is pruning
    * alongside, rather than deleting files and writing the index as two separate steps.
    */
  private def pruneHistory(index: SessionIndex): (SessionIndex, List[String]) =
    val namedSessions = index.sessions.filterNot(_.id == defaultSessionId)
    val excess        = namedSessions.size - policy.maxSessionHistory
    if excess <= 0 then (index, Nil)
    else
      val toPrune = namedSessions.sortBy(_.updatedAtEpochMillis).take(excess)
      val pruned  = toPrune.map(_.id).toSet
      val prunedIndex = index.copy(
        sessions = index.sessions.filterNot(s => pruned.contains(s.id)),
        currentSessionId = index.currentSessionId.filterNot(pruned.contains)
      )
      (prunedIndex, toPrune.map(_.sessionFileName))

  private def currentTimeMillis(): IO[Long] =
    IO.realTime.map(_.toMillis)

object SessionManager:

  /** The current session as a save left it: the index and state written, and the stamp its session file then had. */
  final private case class SavedSession(
      sessionFileName: String,
      index: SessionIndex,
      state: SessionState,
      sessionFileStamp: FileStamp
  ):
    // Equal but for the index's update time, which a save with nothing to write leaves alone.
    def matches(fileName: String, current: SessionIndex, candidate: SessionState): Boolean =
      sessionFileName == fileName && index == current && state == candidate

  /** Create a SessionManager with the default session root directory.
    */
  def create(
    themeManager: AppThemeManager,
    logger: Logger[IO],
    policy: SessionPolicy = SessionPolicy()
  ): SessionManager =
    new SessionManager(defaultSessionRoot(), themeManager, logger, policy)

  /** Create a SessionManager with a custom session root directory.
    */
  def create(
    sessionRoot: Path,
    themeManager: AppThemeManager,
    logger: Logger[IO],
    policy: SessionPolicy
  ): SessionManager =
    new SessionManager(sessionRoot, themeManager, logger, policy)

  private[session] val IndexFileName         = "session-index.json"
  private[session] val PendingFileName       = "session-write.pending.json"
  private[session] val SessionsDirectoryName = "sessions"

  // The per-segment symlink walk below is O(path depth); left as-is rather than short-circuited for shallow
  // paths because session file names are one segment in practice (`canonicalSessionFileName` only ever emits
  // "<uuid>.json" or the fixed default name) -- so the loop already costs a single `Files.isSymbolicLink` call
  // per save/read, and there is no deep-path case in real use worth special-casing at the risk of weakening the
  // traversal defense for a hand-crafted `sessionFileName`.
  /** `sessionFileName` inside `sessionsRoot`, or `None` for a name that would reach outside it or through a link. */
  private[session] def safeSessionPath(sessionsRoot: Path, sessionFileName: String): Option[Path] =
    val portableName = sessionFileName.replace('\\', '/')
    Try {
      val path                = Paths.get(portableName)
      val resolved            = sessionsRoot.resolve(portableName).normalize
      val windowsAbsolute     = portableName.matches("^[A-Za-z]:/.*") || portableName.startsWith("//")
      val sessionsRootSymlink = Files.isSymbolicLink(sessionsRoot)
      val relative            = sessionsRoot.relativize(resolved)
      val hasSymlink = (0 until relative.getNameCount).exists { index =>
        Files.isSymbolicLink(sessionsRoot.resolve(relative.subpath(0, index + 1)))
      }
      if !sessionsRootSymlink && !windowsAbsolute && !path.isAbsolute && resolved.startsWith(
            sessionsRoot
          ) && resolved != sessionsRoot && !hasSymlink
      then Some(resolved)
      else None
    }.toOption.flatten

  /** Get the default session root directory.
    */
  def defaultSessionRoot(): Path =
    val userHome = System.getProperty("user.home")
    Paths.get(userHome, ".serenity")

  /** Session persistence policy configuration.
    */
  final case class SessionPolicy(
      saveOnFileChange: Boolean = true,
      saveOnAppClose: Boolean = true,
      saveInterval: Option[scala.concurrent.duration.FiniteDuration] = None,
      persistUnsavedBuffers: Boolean = false,
      maxSessionHistory: Int = 5,
      maxUndoDepth: Int = 1000,
      saveOnEditIdle: Option[scala.concurrent.duration.FiniteDuration] = None
  )

  object SessionPolicy:
    /** The GUI and TUI policy: unsaved edits reach the session a second after typing pauses, so a crash keeps them. */
    val interactive: SessionPolicy = SessionPolicy(saveOnEditIdle = Some(1.second))

/** Session persistence integration for StateManager.
  */
class SessionPersistence(
    sessionManager: SessionManager,
    policy: SessionManager.SessionPolicy
):

  /** Trigger session save based on policy.
    */
  def maybeSaveSession(appState: AppState, trigger: SessionSaveTrigger): IO[Unit] =
    val shouldSave = trigger match
      case SessionSaveTrigger.FileChange => policy.saveOnFileChange
      case SessionSaveTrigger.AppClose   => policy.saveOnAppClose
      case SessionSaveTrigger.Manual     => true
      case SessionSaveTrigger.Interval   => policy.saveInterval.isDefined
      case SessionSaveTrigger.EditIdle   => policy.saveOnEditIdle.isDefined

    if shouldSave then sessionManager.saveSession(appState)
    else IO.unit

  /** Auto-save session when buffers change.
    */
  def onBufferChange(appState: AppState): IO[Unit] =
    maybeSaveSession(appState, SessionSaveTrigger.FileChange)

  /** Save session on application close.
    */
  def onAppClose(appState: AppState): IO[Unit] =
    maybeSaveSession(appState, SessionSaveTrigger.AppClose)

enum SessionSaveTrigger:
  case FileChange
  case AppClose
  case Manual
  case Interval
  case EditIdle
