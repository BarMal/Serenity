package com.serenity.app

import java.nio.file.Path

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.io.{DocumentPrefetch, FileManager, LocalDocumentStorageProvider}
import com.serenity.rope.Balance
import com.serenity.session.{SessionDecodes, SessionManager}
import com.serenity.state.manager.StateManager

/** What a launch reads and decodes while the fonts, display and window come up, not after them (#2422): the current
  * session, and the file the command line names. Neither is waited for here: the first caller joins the work or does it
  * itself, as it would have without.
  */
final case class StartupPrefetch(sessions: SessionDecodes, launchDocument: DocumentPrefetch)

object StartupPrefetch:

  /** Starts both: the session under `sessionRootOverride`, or the default root, and `launchFile` if there is one. */
  def start(sessionRootOverride: Option[Path], launchFile: Option[Path])(using Balance): IO[StartupPrefetch] =
    val sessionRoot = sessionRootOverride.getOrElse(SessionManager.defaultSessionRoot())
    val prefetch    = StartupPrefetch(SessionDecodes(), DocumentPrefetch())
    val reader      = new FileManager(LocalDocumentStorageProvider(), prefetch.launchDocument)
    (prefetch.sessions.prefetchCurrent(sessionRoot) &>
      launchFile.traverse_(reader.prefetch(_, StateManager.LoadingBufferId))).start.as(prefetch)
