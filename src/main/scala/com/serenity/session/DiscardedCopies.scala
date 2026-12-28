package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.jdk.CollectionConverters.*

import cats.effect.{IO, Ref}
import cats.effect.std.Mutex
import cats.syntax.all.*
import com.serenity.io.AtomicFileWriter
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Decoder, Encoder}
import org.typelevel.log4cats.Logger

/** Why a copy was kept: the choice that would otherwise have thrown its text away. */
enum DiscardReason(val description: String):
  case ClosedWithoutSaving  extends DiscardReason("Closed without saving")
  case ReloadedFromDisk     extends DiscardReason("Replaced by the file on disk")
  case ReopenedWithEncoding extends DiscardReason("Replaced by reopening in another encoding")
  case OverwrittenOnDisk    extends DiscardReason("Overwritten on disk")
  case RecordLost           extends DiscardReason("Kept before the list of copies became unreadable")

object DiscardReason:
  given Encoder[DiscardReason] = Encoder.encodeString.contramap(_.toString)
  given Decoder[DiscardReason] =
    Decoder.decodeString.emap(name => values.find(_.toString == name).toRight(s"Unknown discard reason $name"))

/** One kept copy. `fileBytesExtension` is set for a file's bytes kept as they were on disk (so a `.docx` stays one),
  * and empty for a buffer's text, kept as UTF-8.
  */
final case class DiscardedCopy(
    label: String,
    originalPath: Option[String],
    reason: DiscardReason,
    keptAtEpochMillis: Long,
    contentFile: String,
    byteLength: Long,
    fileBytesExtension: Option[String]
):

  /** Names this copy among the others, for a command to carry. */
  def id: String = s"$keptAtEpochMillis-$contentFile"

object DiscardedCopy:
  given Encoder[DiscardedCopy] = deriveEncoder
  given Decoder[DiscardedCopy] = deriveDecoder

/** The copies kept behind every choice that throws text away (Close Anyway, Reload, Open from disk, Reopen as another
  * encoding, Overwrite), one store for the whole session root rather than per named session, so switching sessions
  * never hides one.
  *
  * Content files are written before the index that names them and pruned only after it, so a crash in between leaves at
  * most an orphan, which the next prune removes. An index that cannot be read is set aside and rebuilt from the content
  * files, since they may be the only copies left.
  */
final class DiscardedCopies private (
    directory: Path,
    logger: Logger[IO],
    clock: IO[Long],
    retention: DiscardedCopies.Retention
):

  // Keeps can overlap (a quit discarding several buffers, an overwrite during a close); each rewrites the one index.
  private val mutex: Ref[IO, Option[Mutex[IO]]] = Ref.unsafe(None)

  private def exclusively[A](work: IO[A]): IO[A] =
    mutex.get
      .flatMap {
        case Some(existing) => IO.pure(existing)
        case None =>
          Mutex[IO].flatMap(fresh =>
            mutex.modify {
              case Some(winner) => (Some(winner), winner)
              case None         => (Some(fresh), fresh)
            }
          )
      }
      .flatMap(_.lock.surround(work))

  private val indexFile = directory.resolve(DiscardedCopies.IndexFileName)

  def keepText(label: String, originalPath: Option[Path], reason: DiscardReason, text: String): IO[DiscardedCopy] =
    keep(label, originalPath, reason, text.getBytes(StandardCharsets.UTF_8), None)

  def keepBytes(
    label: String,
    originalPath: Option[Path],
    reason: DiscardReason,
    bytes: Array[Byte],
    extension: String
  ): IO[DiscardedCopy] =
    keep(label, originalPath, reason, bytes, Some(DiscardedCopies.plainExtension(extension)))

  /** Newest first, once retention has let go of what it no longer covers. */
  def list: IO[List[DiscardedCopy]] =
    exclusively(prunedNow)

  def read(copy: DiscardedCopy): IO[Array[Byte]] =
    IO.blocking(Files.readAllBytes(pathOf(copy)))

  /** Where `copy`'s content lies, named by what it holds: text as `.txt`, a file's bytes under its own extension. */
  def pathOf(copy: DiscardedCopy): Path =
    directory.resolve(copy.contentFile)

  /** Lets go of what retention no longer covers, with no new copy. */
  def prune: IO[Unit] =
    exclusively(prunedNow).void

  private def prunedNow: IO[List[DiscardedCopy]] =
    (clock, readIndex).flatMapN { (now, entries) =>
      val kept = retention.keptOf(entries, now)
      IO.whenA(kept != entries)(writeIndex(kept)) >> removeUnnamed(kept).as(kept)
    }

  private def keep(
    label: String,
    originalPath: Option[Path],
    reason: DiscardReason,
    bytes: Array[Byte],
    extension: Option[String]
  ): IO[DiscardedCopy] =
    exclusively(
      for
        now <- clock
        name = s"${ContentAddressedFiles.digest(bytes)}.${extension.getOrElse(DiscardedCopies.TextExtension)}"
        existing <- readIndex
        _        <- IO.blocking(Files.createDirectories(directory))
        _        <- ContentAddressedFiles.ensure(directory.resolve(name), IO.pure(bytes))
        entry = DiscardedCopy(
          label,
          originalPath.map(_.toString),
          reason,
          now,
          name,
          bytes.length.toLong,
          extension
        )
        kept = retention.keptOf(entry :: existing, now)
        _ <- writeIndex(kept)
        _ <- removeUnnamed(kept)
      yield entry
    )

  /** Newest first. An index that cannot be read is set aside and rebuilt from the content files still here, so the
    * copies it named stay listed, readable and under retention rather than being pruned as orphans.
    */
  private def readIndex: IO[List[DiscardedCopy]] =
    IO.blocking(Files.exists(indexFile)).flatMap {
      case false => IO.pure(Nil)
      case true =>
        IO.blocking(Files.readString(indexFile)).map(decode[List[DiscardedCopy]](_)).flatMap {
          case Right(entries) => IO.pure(entries)
          case Left(error)    => setIndexAside(error) >> rebuiltIndex
        }
    }

  private def rebuiltIndex: IO[List[DiscardedCopy]] =
    IO.blocking {
      val listing = Files.list(directory)
      try
        listing
          .iterator()
          .asScala
          .filter(path => DiscardedCopies.ContentFileName.matches(path.getFileName.toString))
          .map(path => DiscardedCopies.recordLost(path, Files.getLastModifiedTime(path).toMillis, Files.size(path)))
          .toList
          .sortBy(-_.keptAtEpochMillis)
      finally listing.close()
    }

  private def setIndexAside(error: Throwable): IO[Unit] =
    clock.flatMap(now =>
      IO.blocking(Files.move(indexFile, directory.resolve(s"${DiscardedCopies.IndexFileName}.unreadable-$now")))
        .void
        .handleErrorWith(moveError => logger.warn(moveError)("[DISCARDED] Could not set an unreadable index aside"))
    ) >> logger.warn(error)("[DISCARDED] The index of kept copies was unreadable and has been set aside")

  private def writeIndex(entries: List[DiscardedCopy]): IO[Unit] =
    AtomicFileWriter.writeString(indexFile, entries.asJson.noSpaces)

  private def removeUnnamed(entries: List[DiscardedCopy]): IO[Unit] =
    val named = entries.map(_.contentFile).toSet
    ContentAddressedFiles.removeExcept(
      directory,
      name => named.contains(name) || name.startsWith(DiscardedCopies.IndexFileName),
      logger
    )

object DiscardedCopies:

  val IndexFileName: String = "index.json"

  /** The folder under the session root that holds the copies. */
  val DirectoryName: String = "discarded"

  private val TextExtension = "txt"

  /** What a copy found without its record is called in the list. */
  val RecordLostLabel: String = "Copy kept before the list became unreadable"

  private[session] val ContentFileName = "[0-9a-f]{64}\\.[a-z0-9]{1,8}".r

  private[session] def recordLost(file: Path, keptAtEpochMillis: Long, byteLength: Long): DiscardedCopy =
    val name      = file.getFileName.toString
    val extension = name.substring(name.indexOf('.') + 1)
    DiscardedCopy(
      RecordLostLabel,
      None,
      DiscardReason.RecordLost,
      keptAtEpochMillis,
      name,
      byteLength,
      Option.when(extension != TextExtension)(extension)
    )

  /** How long and how much is kept. The newest copy is always kept, whatever its size. */
  final case class Retention(maxAge: FiniteDuration, maxEntries: Int, maxBytes: Long):

    /** `entries` newest first, as kept at `now`. */
    def keptOf(entries: List[DiscardedCopy], now: Long): List[DiscardedCopy] =
      entries match
        case Nil => Nil
        case newest :: older =>
          val young = older.filter(entry => now - entry.keptAtEpochMillis <= maxAge.toMillis).take(maxEntries - 1)
          val withinBytes =
            young
              .scanLeft(newest.byteLength)(_ + _.byteLength)
              .drop(1)
              .zip(young)
              .takeWhile((total, _) => total <= maxBytes)
              .map((_, entry) => entry)
          newest :: withinBytes

  object Retention:
    val default: Retention = Retention(maxAge = 30.days, maxEntries = 100, maxBytes = 256L * 1024 * 1024)

  def create(
    directory: Path,
    logger: Logger[IO],
    clock: IO[Long] = IO.realTime.map(_.toMillis),
    retention: Retention = Retention.default
  ): DiscardedCopies =
    new DiscardedCopies(directory, logger, clock, retention)

  /** Letters and digits only, so a file's own name can never steer where its copy is written. */
  private[session] def plainExtension(extension: String): String =
    val plain = extension.toLowerCase(java.util.Locale.ROOT).filter(c => c.isLetterOrDigit && c < 128)
    if plain.nonEmpty && plain.length <= 8 && plain == extension.toLowerCase(java.util.Locale.ROOT) then plain
    else "bin"
