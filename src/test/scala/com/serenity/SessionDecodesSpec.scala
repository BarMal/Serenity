package com.serenity

import java.nio.file.{Files, Path}

import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.jdk.CollectionConverters.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import com.serenity.io.{FileStamp, SettledClock}
import com.serenity.session.{SessionDecodes, SessionManager, UnreadableReason}
import com.serenity.state.models.*
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A launch with a saved session decodes it once: the theme read, the unreadable check and the restore share one decode
  * per file stamp, and a decode started early, off the startup path, is joined rather than repeated (#2422).
  */
class SessionDecodesSpec extends AnyFlatSpec with Matchers with OptionValues with StateManagerTestSupport:

  /** Reads through to the file, counting each read. */
  final private class CountingReads(reads: Ref[IO, Int]):
    val read: Path => IO[String] = path => reads.update(_ + 1) >> IO.blocking(Files.readString(path))
    def count: IO[Int]           = reads.get

  private def countingReads: IO[CountingReads] = Ref.of[IO, Int](0).map(CountingReads(_))

  private def decodes(reads: CountingReads, clock: IO[FiniteDuration] = SettledClock.aMinuteAhead): SessionDecodes =
    SessionDecodes(clock, FileStamp.filesystem, reads.read)

  private def managerAt(root: Path, decodes: SessionDecodes): SessionManager =
    SessionManager(
      root,
      AppThemeManager.create,
      testLogger("SessionDecodesSpec"),
      SessionManager.SessionPolicy.interactive,
      clock = SettledClock.aMinuteAhead,
      decodes = decodes
    )

  private def plainManagerAt(root: Path): SessionManager =
    SessionManager(
      root,
      AppThemeManager.create,
      testLogger("SessionDecodesSpec"),
      SessionManager.SessionPolicy.interactive,
      clock = SettledClock.aMinuteAhead
    )

  private def sessionFile(root: Path): Path = root.resolve("sessions").resolve("session.json")

  private def entries(directory: Path): List[String] =
    val stream = Files.list(directory)
    try stream.iterator.asScala.map(_.getFileName.toString).toList
    finally stream.close()

  private def dirtyState(text: String): AppState =
    val initial  = AppState.initial(com.serenity.config.AppConfig.conventional)
    val bufferId = initial.persisted.bufferOrder.head
    val buffer   = Buffer.fromString(bufferId, text)
    val dirty    = buffer.copy(document = buffer.document.copy(isDirty = true))
    initial.copy(persisted = initial.persisted.copy(buffers = Map(bufferId -> dirty)))

  private def savedSession(text: String = "a saved draft"): IO[Path] =
    for
      root <- IO.blocking(TestTemp.directory("session-decodes"))
      _    <- plainManagerAt(root).saveSession(dirtyState(text))
    yield root

  /** A saved session cut off just after its buffer's content reference, as an interrupted write would leave it. */
  private def corruptSession(text: String = "an unsaved draft"): IO[Path] =
    val reference               = "\"contentRef\"\\s*:\\s*\"[0-9a-f]+\"".r
    def truncated(json: String) = reference.findFirstMatchIn(json).fold(json)(found => json.take(found.end))
    savedSession(text).flatTap(root =>
      IO.blocking(Files.writeString(sessionFile(root), truncated(Files.readString(sessionFile(root)))))
    )

  "SessionDecodes" should "read an unchanged session file once however often it is asked for" in {
    val program = for
      root  <- savedSession()
      reads <- countingReads
      cache = decodes(reads)
      first  <- cache.decoded(sessionFile(root))
      second <- cache.decoded(sessionFile(root))
      count  <- reads.count
    yield
      count shouldBe 1
      second shouldBe first

    program.unsafeRunSync()
  }

  it should "read the file again once its stamp has changed" in {
    val program = for
      root  <- savedSession("before")
      reads <- countingReads
      cache = decodes(reads)
      _     <- cache.decoded(sessionFile(root))
      _     <- plainManagerAt(root).saveSession(dirtyState("after, and longer"))
      _     <- cache.decoded(sessionFile(root))
      count <- reads.count
    yield count shouldBe 2

    program.unsafeRunSync()
  }

  it should "read the file every time while it is too young for its stamp to vouch for it" in {
    val program = for
      root  <- savedSession()
      reads <- countingReads
      cache = decodes(reads, clock = IO.pure(0.nanos))
      _     <- cache.decoded(sessionFile(root))
      _     <- cache.decoded(sessionFile(root))
      count <- reads.count
    yield count shouldBe 2

    program.unsafeRunSync()
  }

  it should "let a caller join a decode already in flight rather than start another" in {
    val program = for
      root    <- savedSession()
      reads   <- countingReads
      started <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      gated = SessionDecodes(
        SettledClock.aMinuteAhead,
        FileStamp.filesystem,
        path => started.complete(()) >> release.get >> reads.read(path)
      )
      early  <- gated.decoded(sessionFile(root)).start
      _      <- started.get
      late   <- gated.decoded(sessionFile(root)).start
      _      <- IO.sleep(50.millis) >> release.complete(())
      first  <- early.joinWithNever
      second <- late.joinWithNever
      count  <- reads.count
    yield
      count shouldBe 1
      second shouldBe first

    program.unsafeRunSync()
  }

  it should "hand every caller the one decode error, without reading the file again" in {
    val program = for
      root  <- corruptSession()
      reads <- countingReads
      cache = decodes(reads)
      first  <- cache.decoded(sessionFile(root)).attempt
      second <- cache.decoded(sessionFile(root)).attempt
      count  <- reads.count
    yield
      count shouldBe 1
      first.isLeft shouldBe true
      second.left.toOption.value should be theSameInstanceAs first.left.toOption.value

    program.unsafeRunSync()
  }

  it should "finish a decode whose first caller was cancelled, so no later caller sees the cancellation as a failure" in {
    val program = for
      root    <- savedSession()
      reads   <- countingReads
      started <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      gated = SessionDecodes(
        SettledClock.aMinuteAhead,
        FileStamp.filesystem,
        path => started.complete(()) >> release.get >> reads.read(path)
      )
      early  <- gated.decoded(sessionFile(root)).start
      _      <- started.get
      cancel <- early.cancel.start
      _      <- IO.sleep(50.millis) >> release.complete(())
      _      <- cancel.joinWithNever
      later  <- gated.decoded(sessionFile(root)).timeout(5.seconds).attempt
      count  <- reads.count
    yield
      later.isRight shouldBe true
      count shouldBe 1

    program.unsafeRunSync()
  }

  "A launch with a saved session" should "decode it once across the theme read, the unreadable check and the restore" in {
    val program = for
      root  <- savedSession()
      reads <- countingReads
      manager = managerAt(root, decodes(reads))
      theme      <- manager.currentSessionThemeName
      unreadable <- manager.setAsideUnreadableCurrentSession()
      restored   <- manager.loadSession()
      again      <- manager.loadSession()
      count      <- reads.count
    yield
      theme shouldBe defined
      unreadable shouldBe None
      restored shouldBe defined
      again shouldBe defined
      count shouldBe 1

    program.unsafeRunSync()
  }

  it should "use the prefetched decode instead of reading the file again" in {
    val program = for
      root  <- savedSession()
      reads <- countingReads
      cache = decodes(reads)
      _ <- cache.prefetchCurrent(root)
      manager = managerAt(root, cache)
      theme    <- manager.currentSessionThemeName
      restored <- manager.loadSession()
      count    <- reads.count
    yield
      theme shouldBe defined
      restored shouldBe defined
      count shouldBe 1

    program.unsafeRunSync()
  }

  "Prefetching an unreadable session" should "leave it in place for the unreadable check to set aside before any save (#2022)" in {
    val program = for
      root     <- corruptSession("my unsaved draft")
      original <- IO.blocking(Files.readString(sessionFile(root)))
      reads    <- countingReads
      cache = decodes(reads)
      _         <- cache.prefetchCurrent(root)
      stillHere <- IO.blocking(Files.readString(sessionFile(root)))
      manager = managerAt(root, cache)
      unreadable <- manager.setAsideUnreadableCurrentSession()
      _          <- manager.saveSession(dirtyState("written after the restore failed"))
      kept = unreadable.value
    yield
      stillHere shouldBe original
      kept.reason shouldBe UnreadableReason.Corrupt
      Files.readString(kept.backup) shouldBe original
      kept.recoveredTexts.map(Files.readString) shouldBe List("my unsaved draft")

    program.unsafeRunSync()
  }

  it should "surface the decode error at startup exactly as a launch without the prefetch does" in {
    def startup(manager: SessionManager) =
      for
        theme      <- manager.currentSessionThemeName
        unreadable <- manager.setAsideUnreadableCurrentSession()
        restored   <- manager.loadSession()
      yield (theme, unreadable.map(kept => (kept.reason, kept.recoveredTexts.map(Files.readString))), restored)

    val program = for
      prefetchedRoot <- corruptSession("my unsaved draft")
      plainRoot      <- corruptSession("my unsaved draft")
      reads          <- countingReads
      cache = decodes(reads)
      _          <- cache.prefetchCurrent(prefetchedRoot)
      prefetched <- startup(managerAt(prefetchedRoot, cache))
      plain      <- startup(plainManagerAt(plainRoot))
    yield
      prefetched shouldBe plain
      prefetched._2 shouldBe defined

    program.unsafeRunSync()
  }

  "A prefetch" should "leave an interrupted write to the first real read of the index" in {
    val program = for
      root    <- savedSession()
      pending <- IO.blocking(Files.writeString(root.resolve("session-write.pending.json"), "{ interrupted"))
      reads   <- countingReads
      _       <- decodes(reads).prefetchCurrent(root)
      count   <- reads.count
    yield
      count shouldBe 0
      Files.readString(pending) shouldBe "{ interrupted"

    program.unsafeRunSync()
  }

  it should "leave a corrupt index to the first real read, which copies it aside" in {
    val program = for
      root  <- savedSession()
      _     <- IO.blocking(Files.writeString(root.resolve("session-index.json"), "{ not an index"))
      reads <- countingReads
      _     <- decodes(reads).prefetchCurrent(root)
      left  <- IO.blocking(entries(root))
      count <- reads.count
    yield
      count shouldBe 0
      left.exists(_.contains(".corrupt-")) shouldBe false

    program.unsafeRunSync()
  }
