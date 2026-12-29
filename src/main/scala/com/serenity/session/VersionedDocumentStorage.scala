package com.serenity.session

import cats.effect.IO
import com.serenity.io.{DocumentStorageProvider, StorageLocation}
import org.typelevel.log4cats.Logger

/** Document storage that keeps a version of each local file a save changes (#1208). Versioning runs after the write, on
  * the save's own lane, and never fails the save: a version that cannot be kept is logged and the save stands.
  */
object VersionedDocumentStorage:

  def around(storage: DocumentStorageProvider, history: RevisionHistory, logger: Logger[IO]): DocumentStorageProvider =
    storage.copy(save =
      (location, content, expected) =>
        storage.save(location, content, expected).flatTap {
          case Right(stored) =>
            location match
              case StorageLocation.Local(path) =>
                history
                  .versionOnSave(path, content, stored.revision.fold("")(_.value))
                  .handleErrorWith(error => logger.warn(error)(s"[HISTORY] Could not keep a version of $path"))
              case _ => IO.unit
          case Left(_) => IO.unit
        }
    )
