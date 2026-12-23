package com.serenity.perf

import java.nio.file.{Files, Path}

import cats.effect.unsafe.IORuntime
import cats.effect.{IO, Resource}
import com.serenity.TestTemp
import com.serenity.lsp.client.LspFramer
import com.serenity.perf.BenchmarkFixtures.largeSingleLineJson
import com.serenity.project.{ProjectTaskDetector, ProjectTaskKind, ProjectTaskTerminal}
import com.serenity.rope.{Balance, Rope}
import com.serenity.ui.terminal.SwingWindow
import io.circe.Json

object PerformanceBenchmarks:

  given Balance = Balance.default

  /** [experiment] Arm 2b of #2464: names a row drawn through Skia, which this arm runs in a JVM of its own. */
  private def isRender(name: String): Boolean =
    name.contains("skia") || name.startsWith("render.") || name.startsWith("laptop.render")

  private val RenderGroupFlag = "--experiment-render-group"

  def main(args: Array[String]): Unit =
    BenchmarkMain.run:
      val renderGroup    = args.contains(RenderGroupFlag)
      val passed         = args.toList.filterNot(_ == RenderGroupFlag)
      val (shard, names) = BenchmarkShard.fromArgs(passed).fold(error => sys.error(error), identity)
      val session        = WarmupExtension.Session.standard()
      val keep: String => Boolean =
        if renderGroup then isRender else name => !isRender(name)
      val forked = if renderGroup then Nil else renderGroupRows(passed)
      val results = withSuiteOnce { (rows, size) =>
        val selected = shard.fold(rows)(_.selectOnce(rows, size)).filter(row => keep(row.name))
        val timed    = BenchmarkRunner.runMatchingOnce(names, selected, session)
        // The retained-heap rows belong to the first shard only, so they are measured once.
        if !renderGroup && shard.forall(_.index == 1) then timed ++ FootprintBenchmarks.runMatching(names) else timed
      }
      BenchmarkRunner.printResults(results)
      forked.foreach(println)

  /** [experiment] Runs this shard's Skia rows first, in a child JVM started as this one was, and returns its CSV rows.
    */
  private def renderGroupRows(passed: List[String]): List[String] =
    import scala.jdk.CollectionConverters.*
    val javaBin = java.nio.file.Path.of(System.getProperty("java.home"), "bin", "java").toString
    val jvmArgs = java.lang.management.ManagementFactory.getRuntimeMXBean.getInputArguments.asScala.toList
    val command = (javaBin :: jvmArgs) ++ List(
      "-cp",
      System.getProperty("java.class.path"),
      "com.serenity.perf.PerformanceBenchmarks"
    ) ++ passed :+ RenderGroupFlag
    val process = new ProcessBuilder(command.asJava).redirectError(ProcessBuilder.Redirect.INHERIT).start()
    val output  = scala.io.Source.fromInputStream(process.getInputStream).getLines().toList
    val exit    = process.waitFor()
    if exit != 0 then sys.error(s"the render-group JVM exited with $exit")
    output.dropWhile(_ != BenchmarkRunner.csvHeader).drop(1).filter(line => line.count(_ == ',') >= 10)

  /** The suite's names, in the order it runs. Declaring a benchmark builds no window and no fixture, so this needs
    * neither.
    */
  private[perf] def names: List[String] =
    import cats.effect.unsafe.implicits.global

    suite(
      unavailable("the benchmark window"),
      unavailable("the present window"),
      unavailable("the project task fixture")
    ).map(_.name)

  private def unavailable[A](what: String): A = sys.error(s"$what exists only while the suite runs")

  /** Hands the whole suite, in the order it runs, to `use` inside the windows it needs. Each benchmark builds its
    * fixture when it is run.
    */
  private[perf] def withSuite[A](use: List[BenchmarkRunner.Benchmark] => A): A =
    import cats.effect.unsafe.implicits.global

    SwingWindow
      .resource(metrics = RenderBenchmarks.cellMetrics, chromeMetrics = RenderBenchmarks.uiMetrics)
      .flatMap(window =>
        LaptopPresentBenchmarks
          .presentWindowResource(RenderBenchmarks.cellMetrics, RenderBenchmarks.uiMetrics)
          .map(window -> _)
      )
      .flatMap(windows => projectTaskFixtureResource.map(projectRoot => windows -> projectRoot))
      .use { case ((window, presentWindow), projectRoot) => IO(use(suite(window, presentWindow, projectRoot))) }
      .unsafeRunSync()

  /** [experiment] [[withSuite]] handing the suite over as rows read once, with its size; the list is built in a frame
    * that has returned, so only the iterator reaches it. Not for merge.
    */
  private def withSuiteOnce[A](use: (Iterator[BenchmarkRunner.Benchmark], Int) => A): A =
    import cats.effect.unsafe.implicits.global

    SwingWindow
      .resource(metrics = RenderBenchmarks.cellMetrics, chromeMetrics = RenderBenchmarks.uiMetrics)
      .flatMap(window =>
        LaptopPresentBenchmarks
          .presentWindowResource(RenderBenchmarks.cellMetrics, RenderBenchmarks.uiMetrics)
          .map(window -> _)
      )
      .flatMap(windows => projectTaskFixtureResource.map(projectRoot => windows -> projectRoot))
      .use {
        case ((window, presentWindow), projectRoot) =>
          IO(use.tupled(suiteOnce(window, presentWindow, projectRoot)))
      }
      .unsafeRunSync()

  private def suiteOnce(window: => SwingWindow, presentWindow: => SwingWindow, projectRoot: => Path)(using
    IORuntime
  ): (Iterator[BenchmarkRunner.Benchmark], Int) =
    val all = suite(window, presentWindow, projectRoot)
    (all.iterator, all.size)

  private def suite(window: => SwingWindow, presentWindow: => SwingWindow, projectRoot: => Path)(using
    IORuntime
  ): List[BenchmarkRunner.Benchmark] =
    val all = benchmarks(window, projectRoot) ++ LaptopFrameBenchmarks.benchmarks(presentWindow) ++
      CacheOwnershipBenchmarks.benchmarks ++ RichDocumentOpenBenchmarks.benchmarks ++ ScalingBenchmarks.benchmarks() ++
      IndexWalkBenchmarks.benchmarks() ++ SkiaFrameBenchmarks.benchmarks ++ LayoutSnapshotBenchmarks.warmSnapshots() ++
      TuiFrameBenchmarks.benchmarks
    val unknown = BenchmarkIterationCounts.JitSettled -- all.map(_.name)
    require(unknown.isEmpty, s"JitSettled names no benchmark: ${unknown.mkString(", ")}")
    val unlisted = AllThreadsRows.unknownIn(all.map(_.name))
    require(unlisted.isEmpty, s"AllThreadsRows names no benchmark: ${unlisted.mkString(", ")}")
    AllThreadsRows(all)

  private def benchmarks(cursorWindow: => SwingWindow, projectRoot: => Path): List[BenchmarkRunner.Benchmark] =
    ropeBenchmarks() ++
      RenderBenchmarks.frameBenchmarks(cursorWindow) ++
      LayoutSnapshotBenchmarks.benchmarks() ++
      CellGridBenchmarks.benchmarks() ++
      ReducerBenchmarks.benchmarks() ++
      ProseTypingBenchmarks.benchmarks() ++
      DamageBenchmarks.benchmarks() ++
      TuiBenchmarks.benchmarks() ++
      CommandRunnerBenchmarks.benchmarks() ++
      ModalWrapBenchmarks.benchmarks() ++
      EditorConfigBenchmarks.benchmarks() ++
      EqualsBenchmarks.benchmarks() ++
      SourceRowCountBenchmarks.benchmarks() ++
      FindReplaceBenchmarks.benchmarks() ++
      BoundaryCacheBenchmarks.benchmarks() ++
      RowCountBenchmarks.benchmarks() ++
      TabStripBenchmarks.benchmarks() ++
      CellGridBenchmarks.floatingChromeBenchmarks() ++
      LaptopFrameBenchmarks.floatingTypingBenchmarks() ++
      lspAndProjectBenchmarks(projectRoot) ++
      RenderBenchmarks.markdownBenchmarks() ++
      MeasuredRowCountBenchmarks.benchmarks()

  private[perf] def ropeBenchmarks(): List[BenchmarkRunner.Benchmark] =
    lazy val jsonText          = largeSingleLineJson(entries = 20_000)
    lazy val jsonSearchResults = Rope(jsonText).searchAll("\"k19999\"")
    lazy val jsonCursorOffset  = Rope(jsonText).lineColumnToOffset(0, jsonText.length - 5)

    BenchmarkRunner.Benchmark.sharing((jsonText, jsonSearchResults, jsonCursorOffset))(
      List(
        BenchmarkRunner.Benchmark(
          "rope.large_json.search",
          3,
          12,
          () => assert(jsonSearchResults.nonEmpty),
          () => Rope(jsonText).searchAll("\"k19999\"")
        ),
        BenchmarkRunner.Benchmark(
          "rope.large_json.cursor_offset",
          BenchmarkIterationCounts.RopeCursorOffsetWarmups,
          20,
          () => assert(jsonCursorOffset == jsonText.length - 5),
          () => Rope(jsonText).lineColumnToOffset(0, jsonText.length - 5),
          settleJit = true
        )
      )
    )

  private def lspAndProjectBenchmarks(projectRoot: => Path): List[BenchmarkRunner.Benchmark] =
    lazy val lspMessages = (1 to 250).toList.map { id =>
      Json.obj("jsonrpc" -> Json.fromString("2.0"), "id" -> Json.fromInt(id), "method" -> Json.fromString("benchmark"))
    }
    lazy val framedLspMessages       = lspMessages.flatMap(LspFramer.encode).toArray
    lazy val root                    = projectRoot
    lazy val projectTask             = ProjectTaskDetector.detect(root, ProjectTaskKind.Test)
    lazy val decodedLspMessages      = decodeLspMessages(framedLspMessages)
    lazy val projectTaskPresentation = projectTask.map(ProjectTaskTerminal.started)
    lazy val largeFrame = List(
      Json.obj(
        "jsonrpc" -> Json.fromString("2.0"),
        "id"      -> Json.fromInt(1),
        "result"  -> Json.fromString("y" * 1_048_576)
      )
    )
    lazy val framedLargeFrame  = largeFrame.flatMap(LspFramer.encode).toArray
    lazy val decodedLargeFrame = decodeLspMessages(framedLargeFrame, PipeReadBytes)

    BenchmarkRunner.Benchmark.sharing(
      (
        lspMessages,
        framedLspMessages,
        root,
        projectTask,
        decodedLspMessages,
        projectTaskPresentation,
        largeFrame,
        framedLargeFrame,
        decodedLargeFrame
      )
    )(
      List(
        BenchmarkRunner.Benchmark(
          "lsp.framer.large_batch",
          3,
          BenchmarkIterationCounts.LspFramer,
          () => assert(decodedLspMessages == lspMessages),
          () => decodeLspMessages(framedLspMessages)
        ),
        BenchmarkRunner.Benchmark(
          "lsp.framer.large_frame",
          3,
          20,
          () => assert(decodedLargeFrame == largeFrame),
          () => decodeLspMessages(framedLargeFrame, PipeReadBytes)
        ),
        BenchmarkRunner.Benchmark(
          "project_task.responsiveness",
          3,
          20,
          () =>
            assert(
              projectTask.exists(command => command.workingDirectory == root && command.executable == "sbt") &&
                projectTaskPresentation.exists(_.contains("Running test task"))
            ),
          () => ProjectTaskDetector.detect(root, ProjectTaskKind.Test).map(ProjectTaskTerminal.started)
        )
      )
    )

  private val PipeReadBytes = 8 * 1024

  private def decodeLspMessages(bytes: Array[Byte], chunkBytes: Int = Int.MaxValue): List[Json] =
    import cats.effect.unsafe.implicits.global

    fs2.Stream
      .chunk(fs2.Chunk.array(bytes))
      .chunkLimit(chunkBytes)
      .unchunks
      .through(LspFramer.decode)
      .compile
      .toList
      .unsafeRunSync()

  private def projectTaskFixtureResource: Resource[IO, Path] =
    Resource.make(
      IO.blocking {
        val root = TestTemp.directory("serenity-performance-project-")
        val _    = Files.writeString(root.resolve("build.sbt"), "// deterministic benchmark fixture\n")
        root
      }
    )(root =>
      IO.blocking {
        val _ = Files.deleteIfExists(root.resolve("build.sbt"))
        val _ = Files.deleteIfExists(root)
        ()
      }
    )

end PerformanceBenchmarks
