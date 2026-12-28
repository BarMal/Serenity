package com.serenity.perf

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.concurrent.atomic.AtomicInteger

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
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
