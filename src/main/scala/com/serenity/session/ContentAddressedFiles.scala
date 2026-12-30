package com.serenity.session

import java.nio.file.{Files, Path}
import java.security.MessageDigest
import java.util.HexFormat

import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.io.AtomicFileWriter
import org.typelevel.log4cats.Logger

/** Files named by the digest of what they hold, so one never changes once written: writing it before the index that
  * names it is safe to interrupt, and pruning happens only after the index is in place. Shared by the session's
  * unsaved-text store and the discarded-copies store.
  */
private[session] object ContentAddressedFiles:

  def digest(bytes: Array[Byte]): String =
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes))

  /** Writes `bytes` to `file` durably unless a file of that name, and so that content, is already there. Returns
    * whether it wrote.
    */
  def ensure(file: Path, bytes: IO[Array[Byte]]): IO[Boolean] =
    IO.blocking(Files.exists(file)).ifM(IO.pure(false), bytes.flatMap(AtomicFileWriter.writeBytes(file, _)).as(true))

  /** Deletes the files directly in `directory` that `keep` rejects; one that fails to go is logged and left. */
  def removeExcept(directory: Path, keep: String => Boolean, logger: Logger[IO]): IO[Unit] =
    IO.blocking {
      if Files.isDirectory(directory) then
        val listing = Files.list(directory)
        try listing.iterator().asScala.filterNot(path => keep(path.getFileName.toString)).toList
        finally listing.close()
      else Nil
    }.flatMap(
      _.traverse_(path =>
        IO.blocking(Files.deleteIfExists(path))
          .void
          .handleErrorWith(error => logger.warn(error)(s"[SESSION] Failed to delete content file $path"))
      )
    )
