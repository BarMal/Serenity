package com.serenity.perf

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.concurrent.atomic.AtomicInteger

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.rope.{Balance, Rope}
import com.serenity.session.RevisionHistory
import org.typelevel.log4cats.noop.NoOpLogger

/** What keeping a version costs a save (#1208), on the save's own lane after the write, for a novel-length document.
  * `changed` compresses and writes a new copy each call; `unchanged` is a save the newest version already holds, which
  * should cost next to nothing.
  */
private[perf] object RevisionHistoryBenchmarks:

  /** About 600 KB of prose, a long novel's worth. */
  private lazy val novel: String = EnglishProse.document(paragraphs = 1100, misspellingEvery = 1000000).text

  final private case class Save(history: RevisionHistory, bytes: Array[Byte], digest: String)

  private def digestOf(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(byte => f"$byte%02x").mkString

  private def historyIn(name: String): RevisionHistory =
    RevisionHistory.create(TestTemp.directory(name).resolve("history"), NoOpLogger.impl[IO])

  private val document = TestTemp.directory("revision-history-bench-docs").resolve("novel.md")

  private given Balance = Balance.default

  private val ListedVersions = 20

  /** A history of [[ListedVersions]] drafts of the novel, kept before word counts were recorded. */
  private def uncountedHistory(): RevisionHistory =
    val history = historyIn("revision-history-bench-listing")
    (1 to ListedVersions).foreach { draft =>
      val bytes = s"$novel\n\nDraft $draft".getBytes(StandardCharsets.UTF_8)
      history.versionOnSave(document, bytes, digestOf(bytes), words = None).unsafeRunSync()
    }
    history

  /** What Version History pays to count a plain-text version: decode it and read the rope's word count. */
  private val countWords: Array[Byte] => IO[Option[Int]] =
    bytes => IO(Some(Rope(new String(bytes, StandardCharsets.UTF_8)).wordCount))

  private val ScannedDocuments = 200

  /** A history of [[ScannedDocuments]] other documents, none of which the opened novel matches. */
  private def manyDocumentsHistory(): RevisionHistory =
    val history = historyIn("revision-history-bench-adopt")
    val folder  = TestTemp.directory("revision-history-bench-adopt-docs")
    (1 to ScannedDocuments).foreach { index =>
      val bytes = s"Chapter $index".getBytes(StandardCharsets.UTF_8)
      history.versionOnSave(folder.resolve(s"chapter-$index.md"), bytes, digestOf(bytes)).unsafeRunSync()
    }
    history

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    val drafts = AtomicInteger(0)
    def changedSave(): Save =
      val bytes = s"$novel\n\nDraft ${drafts.incrementAndGet()}".getBytes(StandardCharsets.UTF_8)
      Save(historyIn("revision-history-bench-changed"), bytes, digestOf(bytes))
    lazy val unchanged: Save =
      val bytes   = novel.getBytes(StandardCharsets.UTF_8)
      val history = historyIn("revision-history-bench-unchanged")
      val save    = Save(history, bytes, digestOf(bytes))
      history.versionOnSave(document, bytes, save.digest).unsafeRunSync()
      save
    lazy val opened: (RevisionHistory, Array[Byte]) =
      (manyDocumentsHistory(), novel.getBytes(StandardCharsets.UTF_8))
    lazy val counted: RevisionHistory =
      val history = uncountedHistory()
      history.versionsWithWords(document, countWords).unsafeRunSync()
      history
    List(
      BenchmarkRunner.Benchmark.fresh("history.version_on_save.changed_novel", warmups = 3, iterations = 12)(
        changedSave()
      )(
        verify = save =>
          save.history.versionOnSave(document, save.bytes, save.digest).unsafeRunSync()
          assert(save.history.versions(document).unsafeRunSync().size == 1)
        ,
        run = save => save.history.versionOnSave(document, save.bytes, save.digest).unsafeRunSync()
      ),
      // The first listing of versions kept before counts were recorded counts each of them and writes the counts back.
      BenchmarkRunner.Benchmark.fresh("history.versions_with_words.first_listing_20", warmups = 1, iterations = 5)(
        uncountedHistory()
      )(
        verify =
          history => assert(history.versionsWithWords(document, countWords).unsafeRunSync().forall(_.words.isDefined)),
        run = history => history.versionsWithWords(document, countWords).unsafeRunSync()
      ),
      BenchmarkRunner.Benchmark.building(counted)(
        BenchmarkRunner.Benchmark(
          "history.versions_with_words.counted_20",
          warmups = 3,
          iterations = 20,
          verify = () => assert(counted.versionsWithWords(document, countWords).unsafeRunSync().size == ListedVersions),
          run = () => counted.versionsWithWords(document, countWords).unsafeRunSync(),
          settleJit = true
        )
      ),
      // What the keeper's worker pays, off the open, when a novel with no history of its own is opened: its digest, then
      // a scan of every other document's newest version for one it was moved from.
      BenchmarkRunner.Benchmark.building(opened)(
        BenchmarkRunner.Benchmark(
          "history.adopt.scan_200_documents",
          warmups = 3,
          iterations = 20,
          verify = () => assert(!opened._1.adoptMoved(document, digestOf(opened._2)).unsafeRunSync()),
          run = () => opened._1.adoptMoved(document, digestOf(opened._2)).unsafeRunSync(),
          settleJit = true
        )
      ),
      BenchmarkRunner.Benchmark.building(unchanged)(
        BenchmarkRunner.Benchmark(
          "history.version_on_save.unchanged_novel",
          warmups = 3,
          iterations = 20,
          verify = () =>
            unchanged.history.versionOnSave(document, unchanged.bytes, unchanged.digest).unsafeRunSync()
            assert(unchanged.history.versions(document).unsafeRunSync().size == 1)
          ,
          run = () => unchanged.history.versionOnSave(document, unchanged.bytes, unchanged.digest).unsafeRunSync(),
          settleJit = true
        )
      )
    )
