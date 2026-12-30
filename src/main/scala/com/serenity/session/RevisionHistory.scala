package com.serenity.session

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.util.HexFormat
import java.util.zip.{GZIPInputStream, GZIPOutputStream}

import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.jdk.CollectionConverters.*
import scala.util.Using

import cats.effect.std.Mutex
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.serenity.io.AtomicFileWriter
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Decoder, Encoder}
import org.typelevel.log4cats.Logger

/** Why a version of a document was kept. */
enum VersionReason:
  case Saved, Draft, BeforeRestore, Named

  /** Found as a copy with no record, after the list of versions became unreadable. */
  case Recovered

object VersionReason:
  given Encoder[VersionReason] = Encoder.encodeString.contramap(_.toString)
  given Decoder[VersionReason] =
    Decoder.decodeString.emap(name => values.find(_.toString == name).toRight(s"Unknown version reason $name"))

/** One version of a document: its content is the gzip of the bytes whose SHA-256 is `digest`. */
final case class Version(
    keptAtEpochMillis: Long,
    reason: VersionReason,
    name: Option[String],
    digest: String,
    compressedBytes: Long,
    // Counted from the saved text when the version is kept; versions kept before counts were recorded have none until
    // a listing counts them.
    words: Option[Int] = None
):
  def contentFile: String = s"$digest.${RevisionHistory.ContentExtension}"

object Version:
  given Encoder[Version] = deriveEncoder
  given Decoder[Version] = deriveDecoder

/** The record of one document's versions, with the path it was saved at, so versions of a file moved or deleted outside
  * Serenity can still be found by where they came from.
  */
final private[session] case class DocumentVersions(path: String, versions: List[Version])

private[session] object DocumentVersions:
  given Encoder[DocumentVersions] = deriveEncoder
  given Decoder[DocumentVersions] = deriveDecoder

/** Earlier versions of each document (#1208), so yesterday's chapter can be got back: a full, compressed copy each time
  * a save changes a document, thinned by age, under a cap for the whole store.
  *
  * Each document has its own folder, wherever [[HistoryLocation]] puts it, holding content files named by the digest of
  * what they hold and an index of its versions, newest first. The content file is written before the index that names
  * it and pruned only after it, so a crash in between leaves at most an orphan. An index that cannot be read is set
  * aside and rebuilt from the content files, which may be the only copies left.
  */
final class RevisionHistory private (
    location: HistoryLocation,
    logger: Logger[IO],
    clock: IO[Long],
    retention: RevisionHistory.Retention
) extends VersionStore:

  // Saves of different documents can overlap, and the size cap reads every folder.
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

  private val prunedThisRun: Ref[IO, Boolean] = Ref.unsafe(false)

  /** A version for a save that wrote `bytes`, whose SHA-256 is `digest`; none when the newest version already holds
    * them. The first of a run first prunes the whole store, which is what keeps it within its cap.
    */
  def versionOnSave(document: Path, bytes: Array[Byte], digest: String, words: Option[Int]): IO[Unit] =
    prunedThisRun.getAndSet(true).flatMap(IO.unlessA(_)(prune)) >>
      keep(document, bytes, digest, VersionReason.Saved, None, words).void

  /** Keeps `bytes` as a version of `document`. A save or a draft identical to the newest version adds nothing; a named
    * version or one taken before a restore is recorded whatever it holds.
    */
  def keep(
    document: Path,
    bytes: Array[Byte],
    digest: String,
    reason: VersionReason,
    name: Option[String],
    words: Option[Int]
  ): IO[Option[Version]] =
    exclusively(
      for
        folder   <- folderOf(document)
        now      <- clock
        existing <- readIndex(folder)
        safeDigest = Option
          .when(RevisionHistory.Digest.matches(digest))(digest)
          .getOrElse(RevisionHistory.sha256(bytes))
        unchanged = existing.headOption.exists(_.digest == safeDigest) &&
          (reason == VersionReason.Saved || reason == VersionReason.Draft)
        kept <-
          if unchanged then IO.none
          else
            for
              _          <- IO.blocking(Files.createDirectories(folder))
              compressed <- IO.blocking(RevisionHistory.gzip(bytes))
              version = Version(now, reason, name, safeDigest, compressed.length.toLong, words)
              _ <- ContentAddressedFiles.ensure(folder.resolve(version.contentFile), IO.pure(compressed))
              thinned = retention.thinned(version :: existing, now)
              _ <- writeIndex(folder, document, thinned)
              _ <- removeUnnamed(folder, thinned)
            yield Some(version)
      yield kept
    )

  /** Newest first. */
  def versions(document: Path): IO[List[Version]] =
    exclusively(folderOf(document).flatMap(readIndex))

  def read(document: Path, version: Version): IO[Array[Byte]] =
    folderOf(document).flatMap(readContent(_, version))

  /** [[versions]], with a word count for each, counting with `count` the versions kept before counts were recorded and
    * writing those counts back, so each is counted once. A version `count` cannot read stays without one.
    */
  def versionsWithWords(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]] =
    exclusively(
      for
        folder   <- folderOf(document)
        existing <- readIndex(folder)
        counted <- existing.traverse(version =>
          if version.words.isDefined then IO.pure(version)
          else
            readContent(folder, version)
              .flatMap(count)
              .handleErrorWith(error =>
                logger.warn(error)(s"[HISTORY] Could not count the words of a version of $document").as(None)
              )
              .map(words => version.copy(words = words))
        )
        _ <- IO.whenA(counted != existing)(writeIndex(folder, document, counted))
      yield counted
    )

  /** Gives `document`, opened with no history of its own, the history it left behind when it was moved or renamed
    * outside Serenity: the one history whose newest version holds `digest` and whose document is no longer where it was
    * kept. A copy (the original still there), a match among several, or a file edited since adopts nothing.
    */
  def adoptMoved(document: Path, digest: String): IO[Boolean] =
    exclusively(
      for
        target   <- folderOf(document)
        hasOwn   <- IO.blocking(Files.exists(target.resolve(RevisionHistory.IndexFileName)))
        adoptees <- if hasOwn then IO.pure(Nil) else movedAway(target, digest)
        adopted <- adoptees match
          case List((folder, record)) => adopt(folder, record, target, document).as(true)
          case _                      => IO.pure(false)
      yield adopted
    )

  private def movedAway(target: Path, digest: String): IO[List[(Path, DocumentVersions)]] =
    documentFolders
      .map(_.filterNot(_ == target))
      .flatMap(
        _.flatTraverse(folder =>
          IO.blocking(Files.exists(folder.resolve(RevisionHistory.IndexFileName))).flatMap {
            case false => IO.pure(Nil)
            case true =>
              readRecord(folder).flatMap(record =>
                if record.path.isEmpty || !record.versions.headOption.exists(_.digest == digest) then IO.pure(Nil)
                else
                  IO.blocking(Files.notExists(Path.of(record.path)))
                    .map(gone => Option.when(gone)(folder -> record).toList)
              )
          }
        )
      )

  private def adopt(folder: Path, record: DocumentVersions, target: Path, document: Path): IO[Unit] =
    IO.blocking {
      if Files.isDirectory(target) then Files.delete(target)
      Files.move(folder, target, StandardCopyOption.ATOMIC_MOVE)
    } >> writeIndex(target, document, record.versions) >>
      logger.info(s"[HISTORY] $document keeps the versions kept for ${record.path}")

  private def readContent(folder: Path, version: Version): IO[Array[Byte]] =
    IO.blocking(RevisionHistory.gunzip(Files.readAllBytes(folder.resolve(version.contentFile))))

  /** Thins every document by age, then lets the oldest versions go, across documents, until the store is within its
    * cap. A named version and each document's newest are never let go.
    */
  def prune: IO[Unit] =
    exclusively(
      for
        now     <- clock
        folders <- documentFolders
        records <- folders.traverse(folder => readRecord(folder).map(folder -> _))
        thinned = records.map((folder, record) =>
          (folder, record.copy(versions = retention.thinned(record.versions, now)))
        )
        capped = retention.capped(thinned)
        _ <- capped.zip(records).traverse_ {
          case ((folder, after), (_, before)) =>
            IO.whenA(after.versions != before.versions)(writeRecord(folder, after)) >> removeUnnamed(
              folder,
              after.versions
            )
        }
      yield ()
    )

  private def folderOf(document: Path): IO[Path] = IO.blocking(location.folderOf(document))

  private def documentFolders: IO[List[Path]] = IO.blocking(location.documentFolders)

  private def readIndex(folder: Path): IO[List[Version]] = readRecord(folder).map(_.versions)

  private def readRecord(folder: Path): IO[DocumentVersions] =
    val index = folder.resolve(RevisionHistory.IndexFileName)
    IO.blocking(Files.exists(index)).flatMap {
      case false => IO.pure(DocumentVersions("", Nil))
      case true =>
        IO.blocking(Files.readString(index)).map(decode[DocumentVersions](_)).flatMap {
          case Right(record) => IO.pure(record)
          case Left(error)   => setIndexAside(folder, error) >> rebuilt(folder)
        }
    }

  private def setIndexAside(folder: Path, error: Throwable): IO[Unit] =
    clock.flatMap(now =>
      IO.blocking(
        Files.move(
          folder.resolve(RevisionHistory.IndexFileName),
          folder.resolve(s"${RevisionHistory.IndexFileName}.unreadable-$now")
        )
      ).void
        .handleErrorWith(moveError => logger.warn(moveError)("[HISTORY] Could not set an unreadable index aside"))
    ) >> logger.warn(error)(s"[HISTORY] The versions of $folder were unreadable and have been rebuilt from their files")

  private def rebuilt(folder: Path): IO[DocumentVersions] =
    IO.blocking {
      val listing = Files.list(folder)
      val versions =
        try
          listing
            .iterator()
            .asScala
            .filter(path => RevisionHistory.ContentFileName.matches(path.getFileName.toString))
            .map(path =>
              Version(
                Files.getLastModifiedTime(path).toMillis,
                VersionReason.Recovered,
                None,
                path.getFileName.toString.stripSuffix(s".${RevisionHistory.ContentExtension}"),
                Files.size(path)
              )
            )
            .toList
            .sortBy(-_.keptAtEpochMillis)
        finally listing.close()
      DocumentVersions("", versions)
    }

  private def writeIndex(folder: Path, document: Path, versions: List[Version]): IO[Unit] =
    writeRecord(folder, DocumentVersions(document.toAbsolutePath.normalize.toString, versions))

  private def writeRecord(folder: Path, record: DocumentVersions): IO[Unit] =
    AtomicFileWriter.writeString(folder.resolve(RevisionHistory.IndexFileName), record.asJson.noSpaces)

  private def removeUnnamed(folder: Path, versions: List[Version]): IO[Unit] =
    val named = versions.map(_.contentFile).toSet
    ContentAddressedFiles.removeExcept(
      folder,
      name => named.contains(name) || name.startsWith(RevisionHistory.IndexFileName),
      logger
    )

object RevisionHistory:

  val IndexFileName: String = "versions.json"

  /** The folder under the session root that holds the versions. */
  val DirectoryName: String = "history"

  private[session] val ContentExtension = "gz"

  private[session] val Digest          = "[0-9a-f]{64}".r
  private[session] val ContentFileName = "[0-9a-f]{64}\\.gz".r

  /** How versions thin with age: every one for `everyVersionFor`, then the newest of each clock hour until `hourlyFor`,
    * of each day until `dailyFor`, and of each week after that; and how much the whole store may hold.
    */
  final case class Retention(
      everyVersionFor: FiniteDuration,
      hourlyFor: FiniteDuration,
      dailyFor: FiniteDuration,
      maxBytes: Long
  ):

    /** `versions` newest first, thinned as at `now`. The newest and every named version stay. */
    def thinned(versions: List[Version], now: Long): List[Version] =
      versions match
        case Nil => Nil
        case newest :: older =>
          val kept = older.foldLeft((Vector(newest), bucketOf(newest, now).toSet)) {
            case ((acc, filled), version) =>
              bucketOf(version, now) match
                case None                                             => (acc :+ version, filled)
                case Some(_) if version.reason == VersionReason.Named => (acc :+ version, filled)
                case Some(bucket) if filled.contains(bucket)          => (acc, filled)
                case Some(bucket)                                     => (acc :+ version, filled + bucket)
          }
          kept._1.toList

    /** `None` while every version of that age is kept; else the bucket of which only the newest is. */
    private def bucketOf(version: Version, now: Long): Option[(Int, Long)] =
      val age = now - version.keptAtEpochMillis
      val at  = version.keptAtEpochMillis
      if age <= everyVersionFor.toMillis then None
      else if age <= hourlyFor.toMillis then Some((1, Math.floorDiv(at, 1.hour.toMillis)))
      else if age <= dailyFor.toMillis then Some((2, Math.floorDiv(at, 1.day.toMillis)))
      else Some((3, Math.floorDiv(at, 7.days.toMillis)))

    /** Lets the oldest versions go, across every document, until the store is within `maxBytes`; a named version and
      * each document's newest stay, so a store holding only those may stay over.
      */
    private[session] def capped[F](records: List[(F, DocumentVersions)]): List[(F, DocumentVersions)] =
      val total = records.map(_._2.versions.map(_.compressedBytes).sum).sum
      val candidates = records.zipWithIndex
        .flatMap {
          case ((_, record), index) =>
            record.versions.drop(1).filterNot(_.reason == VersionReason.Named).map(index -> _)
        }
        .sortBy(_._2.keptAtEpochMillis)
      val (_, dropped) = candidates.foldLeft((total, Set.empty[(Int, Version)])) {
        case ((remaining, acc), candidate) =>
          if remaining <= maxBytes then (remaining, acc)
          else (remaining - candidate._2.compressedBytes, acc + candidate)
      }
      records.zipWithIndex.map {
        case ((folder, record), index) =>
          folder -> record.copy(versions = record.versions.filterNot(version => dropped.contains(index -> version)))
      }

  object Retention:
    val default: Retention =
      Retention(everyVersionFor = 1.day, hourlyFor = 7.days, dailyFor = 90.days, maxBytes = 1024L * 1024 * 1024)

  def create(
    location: HistoryLocation,
    logger: Logger[IO],
    clock: IO[Long],
    retention: Retention
  ): RevisionHistory =
    new RevisionHistory(location, logger, clock, retention)

  /** Versions kept under `root`, one folder per document: see [[HistoryLocation.under]]. */
  def create(
    root: Path,
    logger: Logger[IO],
    clock: IO[Long] = IO.realTime.map(_.toMillis),
    retention: Retention = Retention.default
  ): RevisionHistory =
    create(HistoryLocation.under(root), logger, clock, retention)

  private[session] def sha256(bytes: Array[Byte]): String =
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes))

  private[session] def gzip(bytes: Array[Byte]): Array[Byte] =
    val out = ByteArrayOutputStream()
    Using.resource(GZIPOutputStream(out))(_.write(bytes))
    out.toByteArray

  private[session] def gunzip(bytes: Array[Byte]): Array[Byte] =
    Using.resource(GZIPInputStream(ByteArrayInputStream(bytes)))(_.readAllBytes())
