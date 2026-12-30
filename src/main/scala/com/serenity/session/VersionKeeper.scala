package com.serenity.session

import java.nio.file.Path

import scala.concurrent.duration.{DurationInt, FiniteDuration}

import cats.effect.std.Queue
import cats.effect.{Deferred, IO, Resource}
import com.serenity.io.SavedDocument
import org.typelevel.log4cats.Logger

/** Keeps versions of documents (#1208) in the order they were asked for, off the save that asked.
  *
  * A save only hands its bytes over: it never waits for a version to be written, and nothing a version's writing does
  * can fail it. One worker writes them in turn, so the newest version is always what the file last held. Anything that
  * needs the versions up to date -- a listing, a version kept before a restore -- waits for the worker to reach it.
  */
trait VersionKeeper:

  /** Queues a version of what a save wrote. Never blocks and never fails. */
  def saved(document: SavedDocument): IO[Unit]

  /** Queues a look for the history `document` left behind if it was moved or renamed outside Serenity, `bytes` being
    * what it was opened holding. Never blocks and never fails.
    */
  def opened(document: Path, bytes: Array[Byte]): IO[Unit]

  /** Keeps `bytes` as a version of `document` once every version queued before it is written, and waits for it: the
    * failure to keep it is raised.
    */
  def keep(
    document: Path,
    bytes: Array[Byte],
    reason: VersionReason,
    name: Option[String],
    words: Option[Int]
  ): IO[Option[Version]]

  /** `document`'s versions, newest first, once every version queued before the call is written. Versions kept before
    * counts were recorded are counted with `count`.
    */
  def versions(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]]

  def read(document: Path, version: Version): IO[Array[Byte]]

object VersionKeeper:

  /** Keeps nothing and lists nothing: for a state manager assembled without a session's history. */
  val disabled: VersionKeeper = new VersionKeeper:
    def saved(document: SavedDocument): IO[Unit]             = IO.unit
    def opened(document: Path, bytes: Array[Byte]): IO[Unit] = IO.unit
    def keep(
      document: Path,
      bytes: Array[Byte],
      reason: VersionReason,
      name: Option[String],
      words: Option[Int]
    ): IO[Option[Version]] = IO.none
    def versions(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]] = IO.pure(Nil)
    def read(document: Path, version: Version): IO[Array[Byte]] =
      IO.raiseError(new NoSuchElementException("No versions are kept"))

  private enum Job:
    case Save(document: SavedDocument)
    case Open(document: Path, bytes: Array[Byte])
    case Keep(run: IO[Option[Version]], done: Deferred[IO, Either[Throwable, Option[Version]]])
    case Reached(done: Deferred[IO, Unit])

  /** A keeper writing to `store`. Released, it first writes what is still queued, for at most `drainFor`, so a save
    * made just before quitting is kept too.
    */
  def resource(
    store: VersionStore,
    logger: Logger[IO],
    drainFor: FiniteDuration = 5.seconds
  ): Resource[IO, VersionKeeper] =
    for
      jobs <- Resource.eval(Queue.unbounded[IO, Job])
      _    <- jobs.take.flatMap(run(store, logger)).foreverM.background
      keeper = queued(store, jobs)
      _ <- Resource.onFinalize(
        reached(jobs)
          .timeoutTo(drainFor, logger.warn("[HISTORY] Stopped before every queued version was kept"))
      )
    yield keeper

  private def run(store: VersionStore, logger: Logger[IO])(job: Job): IO[Unit] =
    job match
      case Job.Save(document) =>
        store
          .versionOnSave(document.path, document.bytes, document.digest, Some(document.words))
          .handleErrorWith(error => logger.warn(error)(s"[HISTORY] Could not keep a version of ${document.path}"))
      case Job.Open(document, bytes) =>
        IO(RevisionHistory.sha256(bytes))
          .flatMap(store.adoptMoved(document, _))
          .void
          .handleErrorWith(error =>
            logger.warn(error)(s"[HISTORY] Could not look for versions $document left behind when it was moved")
          )
      case Job.Keep(keep, done) => keep.attempt.flatMap(done.complete).void
      case Job.Reached(done)    => done.complete(()).void

  private def reached(jobs: Queue[IO, Job]): IO[Unit] =
    Deferred[IO, Unit].flatMap(done => jobs.offer(Job.Reached(done)) >> done.get)

  private def queued(store: VersionStore, jobs: Queue[IO, Job]): VersionKeeper = new VersionKeeper:

    def saved(document: SavedDocument): IO[Unit] = jobs.offer(Job.Save(document))

    def opened(document: Path, bytes: Array[Byte]): IO[Unit] = jobs.offer(Job.Open(document, bytes))

    def keep(
      document: Path,
      bytes: Array[Byte],
      reason: VersionReason,
      name: Option[String],
      words: Option[Int]
    ): IO[Option[Version]] =
      Deferred[IO, Either[Throwable, Option[Version]]].flatMap(done =>
        jobs.offer(Job.Keep(store.keep(document, bytes, "", reason, name, words), done)) >>
          done.get.flatMap(IO.fromEither)
      )

    def versions(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]] =
      reached(jobs) >> store.versionsWithWords(document, count)

    def read(document: Path, version: Version): IO[Array[Byte]] = store.read(document, version)
