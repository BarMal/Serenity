package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** The revision history's store (#1208): a compressed copy of a document each time a save changes it, thinned by age so
  * yesterday's chapter can be got back without the store growing without bound.
  */
class RevisionHistorySpec extends AnyFlatSpec with Matchers:

  private val Hour = 1.hour.toMillis
  private val Day  = 1.day.toMillis

  private def root(): Path = TestTemp.directory("revision-history").resolve("history")

  private def document(name: String = "chapter-1.md"): Path =
    TestTemp.directory("revision-history-docs").resolve(name)

  private def digest(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(byte => f"$byte%02x").mkString

  private def utf8(text: String): Array[Byte] = text.getBytes(StandardCharsets.UTF_8)

  private def historyAt(
    at: Path,
    now: Ref[IO, Long],
    retention: RevisionHistory.Retention = RevisionHistory.Retention.default
  ): IO[RevisionHistory] =
    IO(RevisionHistory.create(at, NoOpLogger.impl[IO], now.get, retention))

  private def saved(history: RevisionHistory, doc: Path, text: String): IO[Unit] =
    val bytes = utf8(text)
    history.versionOnSave(doc, bytes, digest(bytes))

  private def filesUnder(at: Path): List[Path] =
    if !Files.isDirectory(at) then Nil
    else
      val walk = Files.walk(at)
      try walk.iterator().asScala.filter(Files.isRegularFile(_)).toList
      finally walk.close()

  behavior of "RevisionHistory"

  it should "give back exactly what was saved, newest first" in {
    val (at, doc) = (root(), document())
    val texts = (for
      now      <- Ref.of[IO, Long](10 * Day)
      history  <- historyAt(at, now)
      _        <- saved(history, doc, "First draft.")
      _        <- now.set(10 * Day + Hour)
      _        <- saved(history, doc, "Second draft.")
      versions <- history.versions(doc)
      read     <- versions.traverse(history.read(doc, _))
    yield (versions.map(v => (v.reason, v.keptAtEpochMillis)), read.map(new String(_, StandardCharsets.UTF_8))))
      .unsafeRunSync()

    texts shouldBe (
      List((VersionReason.Saved, 10 * Day + Hour), (VersionReason.Saved, 10 * Day)),
      List("Second draft.", "First draft.")
    )
  }

  it should "store a copy compressed" in {
    val (at, doc) = (root(), document())
    val text      = "All work and no play. " * 2000
    (for
      now     <- Ref.of[IO, Long](Day)
      history <- historyAt(at, now)
      _       <- saved(history, doc, text)
    yield ()).unsafeRunSync()

    val stored = filesUnder(at).filter(_.getFileName.toString.endsWith(".gz")).map(Files.size)
    stored should have size 1
    stored.sum should be < (utf8(text).length / 10).toLong
  }

  it should "take no new version when a save changed nothing" in {
    val (at, doc) = (root(), document())
    val count = (for
      now      <- Ref.of[IO, Long](Day)
      history  <- historyAt(at, now)
      _        <- saved(history, doc, "Same words.")
      _        <- now.set(Day + Hour)
      _        <- saved(history, doc, "Same words.")
      versions <- history.versions(doc)
    yield versions.size).unsafeRunSync()

    count shouldBe 1
  }

  it should "keep each document's history apart" in {
    val (at, one, two) = (root(), document("one.md"), document("two.md"))
    val (ofOne, ofTwo) = (for
      now     <- Ref.of[IO, Long](Day)
      history <- historyAt(at, now)
      _       <- saved(history, one, "One.")
      _       <- saved(history, two, "Two.")
      _       <- saved(history, two, "Two, again.")
      a       <- history.versions(one)
      b       <- history.versions(two)
    yield (a.size, b.size)).unsafeRunSync()

    (ofOne, ofTwo) shouldBe (1, 2)
  }

  it should "keep a version under a name even when its content is already the newest" in {
    val (at, doc) = (root(), document())
    val reasons = (for
      now     <- Ref.of[IO, Long](Day)
      history <- historyAt(at, now)
      _       <- saved(history, doc, "Chapter done.")
      bytes = utf8("Chapter done.")
      _        <- history.keep(doc, bytes, digest(bytes), VersionReason.Named, Some("Sent to editor"))
      versions <- history.versions(doc)
    yield versions.map(v => (v.reason, v.name))).unsafeRunSync()

    reasons shouldBe List((VersionReason.Named, Some("Sent to editor")), (VersionReason.Saved, None))
  }

  it should "keep every version of the last day, then the newest of each hour, day and week" in {
    val (at, doc) = (root(), document())
    val now0      = 400 * Day
    val ages = List(
      30 * 60 * 1000L,             // 30 min: within the day, kept
      2 * Hour,                    // within the day, kept
      2 * Hour + 10 * 60 * 1000L,  // within the day, kept
      30 * Hour + 10 * 60 * 1000L, // one clock hour: the newer is kept
      30 * Hour + 40 * 60 * 1000L, // the same clock hour, older: dropped
      3 * Day,                     // its own hour, kept
      10 * Day + 2 * Hour,         // one calendar day: the newer is kept
      10 * Day + 5 * Hour,         // the same day, older: dropped
      200 * Day,                   // one week: the newer is kept
      201 * Day                    // the same week, older: dropped
    )
    val kept = (for
      now     <- Ref.of[IO, Long](0L)
      history <- historyAt(at, now)
      _ <- ages.reverse.zipWithIndex.traverse_((age, i) => now.set(now0 - age) >> saved(history, doc, s"draft $i"))
      _ <- now.set(now0)
      _ <- history.prune
      versions <- history.versions(doc)
    yield versions.map(v => now0 - v.keptAtEpochMillis)).unsafeRunSync()

    kept shouldBe List(
      30 * 60 * 1000L,
      2 * Hour,
      2 * Hour + 10 * 60 * 1000L,
      30 * Hour + 10 * 60 * 1000L,
      3 * Day,
      10 * Day + 2 * Hour,
      200 * Day
    )
  }

  it should "never let go of a named version or a document's newest, however old" in {
    val (at, doc) = (root(), document())
    val names = (for
      now     <- Ref.of[IO, Long](Day)
      history <- historyAt(at, now)
      bytes = utf8("Old named")
      _        <- history.keep(doc, bytes, digest(bytes), VersionReason.Named, Some("First complete draft"))
      _        <- now.set(2 * Day)
      _        <- saved(history, doc, "Week one")
      _        <- now.set(3 * Day)
      _        <- saved(history, doc, "Week one, later")
      _        <- now.set(1000 * Day)
      _        <- history.prune
      versions <- history.versions(doc)
    yield versions.map(v => v.name.getOrElse(v.reason.toString))).unsafeRunSync()

    names shouldBe List("Saved", "First complete draft")
  }

  it should "stay within its size cap by letting the oldest go first, across documents" in {
    val (at, one, two)           = (root(), document("one.md"), document("two.md"))
    def noise(seed: Int): String = scala.util.Random(seed).alphanumeric.take(4000).mkString
    val retention                = RevisionHistory.Retention.default.copy(maxBytes = 12 * 1024)
    val (ofOne, ofTwo) = (for
      now     <- Ref.of[IO, Long](Day)
      history <- historyAt(at, now, retention)
      _       <- (1 to 4).toList.traverse_(i => now.set(Day + i) >> saved(history, one, noise(i)))
      _       <- (5 to 6).toList.traverse_(i => now.set(Day + i) >> saved(history, two, noise(i)))
      _       <- history.prune
      a       <- history.versions(one)
      b       <- history.versions(two)
    yield (a.map(_.keptAtEpochMillis), b.map(_.keptAtEpochMillis))).unsafeRunSync()

    ofTwo shouldBe List(Day + 6, Day + 5)
    ofOne.headOption shouldBe Some(Day + 4)
    ofOne should not contain (Day + 1)
    filesUnder(at).filter(_.getFileName.toString.endsWith(".gz")).map(Files.size).sum should be <= (12L * 1024)
  }

  it should "set an unreadable index aside and rebuild it from the copies still there" in {
    val (at, doc) = (root(), document())
    // A rebuilt version takes its time from its file, so this clock runs on real time.
    val start = System.currentTimeMillis()
    val (texts, reasons) = (for
      now     <- Ref.of[IO, Long](start)
      history <- historyAt(at, now)
      _       <- saved(history, doc, "Before")
      index <- IO(
        filesUnder(at).find(_.getFileName.toString == RevisionHistory.IndexFileName).getOrElse(fail("no index"))
      )
      _        <- IO.blocking(Files.writeString(index, "{ broken"))
      _        <- now.set(start + Hour)
      _        <- saved(history, doc, "After")
      versions <- history.versions(doc)
      read     <- versions.traverse(history.read(doc, _))
    yield (read.map(new String(_, StandardCharsets.UTF_8)), versions.map(_.reason))).unsafeRunSync()

    texts shouldBe List("After", "Before")
    reasons shouldBe List(VersionReason.Saved, VersionReason.Recovered)
  }

  it should "remove a copy left behind by a crash before its index entry was written" in {
    val (at, doc) = (root(), document())
    val gz = (for
      now     <- Ref.of[IO, Long](Day)
      history <- historyAt(at, now)
      _       <- saved(history, doc, "Real")
      folder = filesUnder(at).headOption.map(_.getParent).getOrElse(fail("no folder"))
      _ <- IO.blocking(Files.write(folder.resolve(("0" * 64) + ".gz"), Array[Byte](1, 2, 3)))
      _ <- now.set(Day + Hour)
      _ <- saved(history, doc, "Real, again")
    yield filesUnder(at).count(_.getFileName.toString.endsWith(".gz"))).unsafeRunSync()

    gz shouldBe 2
  }

  it should "lose no version when saves overlap" in {
    val (at, doc) = (root(), document())
    val count = (for
      now      <- Ref.of[IO, Long](Day)
      history  <- historyAt(at, now)
      _        <- (1 to 12).toList.parTraverse_(i => saved(history, doc, s"draft $i"))
      versions <- history.versions(doc)
    yield versions.size).unsafeRunSync()

    count shouldBe 12
  }

  it should "have no versions of a document never saved" in {
    (for
      now      <- Ref.of[IO, Long](Day)
      history  <- historyAt(root(), now)
      versions <- history.versions(document("never.md"))
    yield versions).unsafeRunSync() shouldBe empty
  }

  "RevisionHistory.Retention.default" should "be the agreed tiers and a 1 GiB cap" in {
    RevisionHistory.Retention.default shouldBe RevisionHistory.Retention(
      everyVersionFor = 1.day,
      hourlyFor = 7.days,
      dailyFor = 90.days,
      maxBytes = 1024L * 1024 * 1024
    )
  }

  "A history location" should "decide alone where a document's versions go" in {
    val doc    = document("beside.md")
    val beside = doc.resolveSibling(".versions")
    val location = new HistoryLocation:
      def folderOf(document: Path): Path = document.resolveSibling(".versions")
      def documentFolders: List[Path]    = List(beside)
    val count = (for
      now     <- Ref.of[IO, Long](Day)
      history <- IO(RevisionHistory.create(location, NoOpLogger.impl[IO], now.get, RevisionHistory.Retention.default))
      _       <- saved(history, doc, "Kept beside the manuscript")
      v       <- history.versions(doc)
    yield v.size).unsafeRunSync()

    count shouldBe 1
    Files.exists(beside.resolve(RevisionHistory.IndexFileName)) shouldBe true
  }
