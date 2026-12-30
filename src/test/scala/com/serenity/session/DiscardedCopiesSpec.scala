package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** The copies kept behind a choice that throws text away (Close Anyway, Reload, Overwrite, ...), so losing text is
  * never the only outcome.
  */
class DiscardedCopiesSpec extends AnyFlatSpec with Matchers:

  private val Day = 1.day.toMillis

  private def directory(): Path = TestTemp.directory("discarded-copies").resolve("discarded")

  private def storeAt(
    at: Path,
    now: Ref[IO, Long],
    retention: DiscardedCopies.Retention = DiscardedCopies.Retention.default
  ): IO[DiscardedCopies] =
    IO(DiscardedCopies.create(at, NoOpLogger.impl[IO], now.get, retention))

  private def filesIn(at: Path): Set[String] =
    if !Files.isDirectory(at) then Set.empty
    else
      val listing = Files.list(at)
      try listing.iterator().asScala.map(_.getFileName.toString).toSet
      finally listing.close()

  private def contentFiles(at: Path): Set[String] = filesIn(at).filterNot(_.startsWith(DiscardedCopies.IndexFileName))

  private def utf8(bytes: Array[Byte]): String = new String(bytes, StandardCharsets.UTF_8)

  behavior of "DiscardedCopies"

  it should "give back the exact text it kept, with what it was and why it was kept" in {
    val at = directory()
    val (listed, text) = (for
      now   <- Ref.of[IO, Long](10 * Day)
      store <- storeAt(at, now)
      kept <- store.keepText(
        "chapter-1.md",
        Some(Path.of("/w/chapter-1.md")),
        DiscardReason.ClosedWithoutSaving,
        "It was."
      )
      listed <- store.list
      text   <- store.read(kept)
    yield (listed, utf8(text))).unsafeRunSync()

    text shouldBe "It was."
    listed.map(copy => (copy.label, copy.originalPath, copy.reason, copy.keptAtEpochMillis)) shouldBe List(
      ("chapter-1.md", Some(Path.of("/w/chapter-1.md").toString), DiscardReason.ClosedWithoutSaving, 10 * Day)
    )
  }

  it should "keep a file's bytes unchanged under its own extension" in {
    val at    = directory()
    val bytes = Array[Byte](80, 75, 3, 4, 0, -1, 10, 13)
    val (kept, read) = (for
      now   <- Ref.of[IO, Long](Day)
      store <- storeAt(at, now)
      kept <- store.keepBytes(
        "draft.docx",
        Some(Path.of("/w/draft.docx")),
        DiscardReason.OverwrittenOnDisk,
        bytes,
        "docx"
      )
      read <- store.read(kept)
    yield (kept, read)).unsafeRunSync()

    read.toSeq shouldBe bytes.toSeq
    kept.contentFile should endWith(".docx")
    kept.fileBytesExtension shouldBe Some("docx")
  }

  it should "name a file's bytes with a plain extension whatever the original file was called" in {
    val at = directory()
    val kept = (for
      now   <- Ref.of[IO, Long](Day)
      store <- storeAt(at, now)
      kept  <- store.keepBytes("odd", None, DiscardReason.OverwrittenOnDisk, Array[Byte](1), "../../x y")
    yield kept).unsafeRunSync()

    kept.contentFile should fullyMatch regex "[0-9a-f]{64}\\.bin"
    contentFiles(at) shouldBe Set(kept.contentFile)
  }

  it should "list the newest copy first" in {
    val at = directory()
    val labels = (for
      now    <- Ref.of[IO, Long](Day)
      store  <- storeAt(at, now)
      _      <- store.keepText("first", None, DiscardReason.ReloadedFromDisk, "one")
      _      <- now.set(2 * Day)
      _      <- store.keepText("second", None, DiscardReason.ReopenedWithEncoding, "two")
      listed <- store.list
    yield listed.map(_.label)).unsafeRunSync()

    labels shouldBe List("second", "first")
  }

  it should "store the same text once however often it is kept" in {
    val at = directory()
    val listed = (for
      now    <- Ref.of[IO, Long](Day)
      store  <- storeAt(at, now)
      _      <- store.keepText("a", None, DiscardReason.ClosedWithoutSaving, "same words")
      _      <- now.set(Day + 1)
      _      <- store.keepText("b", None, DiscardReason.ClosedWithoutSaving, "same words")
      listed <- store.list
    yield listed).unsafeRunSync()

    listed.map(_.label) shouldBe List("b", "a")
    contentFiles(at).size shouldBe 1
  }

  it should "let a copy go once it is older than the retention age, keeping the newest" in {
    val at        = directory()
    val retention = DiscardedCopies.Retention(maxAge = 30.days, maxEntries = 100, maxBytes = 1L << 20)
    val (labels, files) = (for
      now    <- Ref.of[IO, Long](Day)
      store  <- storeAt(at, now, retention)
      _      <- store.keepText("old", None, DiscardReason.ClosedWithoutSaving, "old text")
      _      <- now.set(32 * Day)
      kept   <- store.keepText("new", None, DiscardReason.ClosedWithoutSaving, "new text")
      listed <- store.list
    yield (listed.map(_.label), kept.contentFile)).unsafeRunSync()

    labels shouldBe List("new")
    contentFiles(at) shouldBe Set(files)
  }

  it should "keep at most the retention count, dropping the oldest" in {
    val at        = directory()
    val retention = DiscardedCopies.Retention(maxAge = 30.days, maxEntries = 3, maxBytes = 1L << 20)
    val labels = (for
      now   <- Ref.of[IO, Long](Day)
      store <- storeAt(at, now, retention)
      _ <- (1 to 5).toList.traverse_(i =>
        now.set(Day + i) >> store.keepText(s"c$i", None, DiscardReason.ClosedWithoutSaving, s"text $i")
      )
      listed <- store.list
    yield listed.map(_.label)).unsafeRunSync()

    labels shouldBe List("c5", "c4", "c3")
    contentFiles(at).size shouldBe 3
  }

  it should "keep within the retention size, dropping the oldest, but always keep the newest" in {
    val at        = directory()
    val retention = DiscardedCopies.Retention(maxAge = 30.days, maxEntries = 100, maxBytes = 10)
    val (afterSmall, afterHuge) = (for
      now        <- Ref.of[IO, Long](Day)
      store      <- storeAt(at, now, retention)
      _          <- store.keepText("a", None, DiscardReason.ClosedWithoutSaving, "aaaa")
      _          <- now.set(Day + 1)
      _          <- store.keepText("b", None, DiscardReason.ClosedWithoutSaving, "bbbb")
      _          <- now.set(Day + 2)
      _          <- store.keepText("c", None, DiscardReason.ClosedWithoutSaving, "cccc")
      afterSmall <- store.list
      _          <- now.set(Day + 3)
      _          <- store.keepText("huge", None, DiscardReason.ClosedWithoutSaving, "h" * 50)
      afterHuge  <- store.list
    yield (afterSmall.map(_.label), afterHuge.map(_.label))).unsafeRunSync()

    afterSmall shouldBe List("c", "b")
    afterHuge shouldBe List("huge")
  }

  it should "remove a content file left behind by a crash before its index entry was written" in {
    val at = directory()
    val (labels, files, keptFile) = (for
      now   <- Ref.of[IO, Long](Day)
      store <- storeAt(at, now)
      _ <- IO.blocking(Files.createDirectories(at)) >> IO.blocking(
        Files.writeString(at.resolve(("0" * 64) + ".txt"), "orphan")
      )
      kept   <- store.keepText("real", None, DiscardReason.ClosedWithoutSaving, "real text")
      listed <- store.list
    yield (listed.map(_.label), contentFiles(at), kept.contentFile)).unsafeRunSync()

    labels shouldBe List("real")
    files shouldBe Set(keptFile)
  }

  it should "prune by age when asked, with no new copy" in {
    val at = directory()
    val labels = (for
      now    <- Ref.of[IO, Long](Day)
      store  <- storeAt(at, now)
      _      <- store.keepText("a", None, DiscardReason.ClosedWithoutSaving, "a")
      _      <- now.set(2 * Day)
      _      <- store.keepText("b", None, DiscardReason.ClosedWithoutSaving, "b")
      _      <- now.set(31 * Day + 1)
      _      <- store.prune
      listed <- store.list
    yield listed.map(_.label)).unsafeRunSync()

    labels shouldBe List("b")
  }

  it should "set an unreadable index aside and keep the copies it named, still listed and readable" in {
    val at = directory()
    val (listed, texts, files, keptFile) = (for
      now    <- Ref.of[IO, Long](Day)
      store  <- storeAt(at, now)
      _      <- store.keepText("before", None, DiscardReason.ClosedWithoutSaving, "before text")
      before <- IO(contentFiles(at))
      _      <- IO.blocking(Files.writeString(at.resolve(DiscardedCopies.IndexFileName), "{ not json"))
      kept   <- store.keepText("after", None, DiscardReason.ClosedWithoutSaving, "after text")
      listed <- store.list
      texts  <- listed.traverse(store.read).map(_.map(utf8))
    yield (listed, texts, (contentFiles(at), before), kept.contentFile)).unsafeRunSync()

    listed.map(copy => (copy.label, copy.reason)) shouldBe List(
      ("after", DiscardReason.ClosedWithoutSaving),
      (DiscardedCopies.RecordLostLabel, DiscardReason.RecordLost)
    )
    texts shouldBe List("after text", "before text")
    files._1 shouldBe files._2 + keptFile
    filesIn(at).exists(name => name.startsWith(DiscardedCopies.IndexFileName + ".unreadable-")) shouldBe true
  }

  it should "lose no copy when several are kept at once" in {
    val at = directory()
    val count = (for
      now   <- Ref.of[IO, Long](Day)
      store <- storeAt(at, now)
      _ <- (1 to 20).toList.parTraverse_(i =>
        store.keepText(s"c$i", None, DiscardReason.ClosedWithoutSaving, s"text $i")
      )
      listed <- store.list
    yield listed.size).unsafeRunSync()

    count shouldBe 20
  }

  it should "list nothing when nothing was ever kept" in {
    val at = directory()
    (for
      now    <- Ref.of[IO, Long](Day)
      store  <- storeAt(at, now)
      listed <- store.list
    yield listed).unsafeRunSync() shouldBe empty
  }

  "DiscardedCopies.Retention.default" should "be thirty days, a hundred copies and 256 MiB" in {
    DiscardedCopies.Retention.default shouldBe DiscardedCopies.Retention(30.days, 100, 256L * 1024 * 1024)
  }
