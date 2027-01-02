package com.serenity

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import com.serenity.testkit.SourcePaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TestSuiteStyleSpec extends AnyFlatSpec with Matchers:

  private val testRoot = Paths.get("src", "test", "scala", "com", "serenity")

  "Normal test suites" should "avoid debug-era names and direct console output" in {
    val violations = scalaTestSources.flatMap { path =>
      val relative = SourcePaths.relative(testRoot, path)
      val content  = Files.readString(path)

      List(
        Option.when(relative.contains("Debug"))(s"$relative uses a debug-era file name"),
        Option.when(DebugSuitePattern.findFirstIn(content).nonEmpty)(s"$relative uses a debug-era suite name"),
        Option.when(!ChildProcessMains(relative) && ConsoleOutputPattern.findFirstIn(content).nonEmpty)(
          s"$relative writes to stdout during normal tests"
        ),
        Option.when(DisabledAnnotationPattern.findFirstIn(content).nonEmpty)(
          s"$relative disables a normal test suite"
        ),
        Option.when(DisabledTestCallPattern.findFirstIn(content).nonEmpty)(
          s"$relative disables a normal test case"
        )
      ).flatten
    }

    violations shouldBe Nil
  }

  it should "block a thread with a wall-clock sleep only where the sleep is the behaviour under test" in {
    val sleepers = scalaTestSources.flatMap { path =>
      val relative = SourcePaths.relative(testRoot, path)
      Option.when(ThreadSleepPattern.findFirstIn(Files.readString(path)).nonEmpty)(relative)
    }.toSet

    val unexpected = sleepers -- ThreadSleepAllowlist.keySet
    val stale      = ThreadSleepAllowlist.keySet -- sleepers

    withClue(
      s"new thread sleeps (wait on a Deferred/latch/awaitEffects, or use TestControl; allowlist only a real-time boundary): $unexpected; "
    )(unexpected shouldBe Set.empty)
    withClue(s"allowlisted files that no longer sleep, remove them from the allowlist: $stale; ")(
      stale shouldBe Set.empty
    )
  }

  it should "hold DisplayExclusive in every spec that shows a real window" in {
    val unguarded = specSourcesWithPerf.flatMap { path =>
      val content  = Files.readString(path)
      val relative = SourcePaths.relative(testRoot, path)
      Option.when(showsRealWindow(content) && !holdsDisplayExclusive(content))(relative)
    }

    withClue(
      s"specs that put a real window on the shared display without DisplayExclusive (screen captures and 'no window open' checks in other specs see it; wrap the code that has the window up in DisplayExclusive): $unguarded; "
    )(unguarded shouldBe Nil)
  }

  it should "recognise the calls that put a real window up, and a spec that takes the lock" in {
    List(
      "val window = new SwingWindow(size, metrics)",
      "SwingWindow.resource(metrics = m).use(_ => IO.unit)",
      "SwingWindowHost\n  .resource(metrics, metrics, mode, None, timings, \"x\")",
      "PerformanceBenchmarks.withSuite(_.size)",
      "LaptopFrameBenchmarks.presentWindowResource(a, b)",
      "frame.setVisible(true)",
      "val f = new JFrame(\"x\")"
    ).foreach(source => withClue(source)(showsRealWindow(source) shouldBe true))
    List(
      "SwingWindow.imageSourceRegion(clip, 200, 100, 200, 100)",
      "new SwingWindow.ReusableImagePool",
      "val shown = window.shownFrames",
      "frame.setVisible(false)"
    ).foreach(source => withClue(source)(showsRealWindow(source) shouldBe false))
    holdsDisplayExclusive("DisplayExclusive(body)") shouldBe true
    holdsDisplayExclusive("DisplayExclusive.withShowingWindowsAfter(body)") shouldBe true
    holdsDisplayExclusive("val x = DisplayExclusive {\n  body\n}") shouldBe true
    holdsDisplayExclusive("DisplayExclusive:\n  body") shouldBe true
    holdsDisplayExclusive("val x = 1") shouldBe false
    holdsDisplayExclusive("// the lock is DisplayExclusive, take it") shouldBe false
  }

  private def specSourcesWithPerf: List[Path] =
    Using.resource(Files.walk(testRoot)) { stream =>
      stream
        .iterator()
        .asScala
        .filter(path => Files.isRegularFile(path))
        .filter(path => path.getFileName.toString.endsWith("Spec.scala"))
        .toList
    }

  private def showsRealWindow(source: String): Boolean = RealWindowPatterns.exists(_.findFirstIn(source).nonEmpty)

  private def holdsDisplayExclusive(source: String): Boolean = TakesDisplayExclusive.findFirstIn(source).nonEmpty

  private val TakesDisplayExclusive = raw"\bDisplayExclusive\s*(\(|\{|:[ \t]*[\r\n]|\.\s*withShowingWindowsAfter)".r

  private val RealWindowPatterns = List(
    raw"\bnew\s+SwingWindow\s*\(",
    raw"\bSwingWindow\s*\.\s*resource\s*\(",
    raw"\bSwingWindowHost\s*\.\s*resource\s*\(",
    raw"\.withSuite\s*\(",
    raw"\bpresentWindowResource\s*\(",
    raw"\.setVisible\s*\(\s*true\s*\)",
    raw"\bnew\s+(JFrame|JWindow|JDialog)\s*\("
  ).map(_.r)

  private def scalaTestSources: List[Path] =
    Using.resource(Files.walk(testRoot)) { stream =>
      stream
        .iterator()
        .asScala
        .filter(path => Files.isRegularFile(path))
        .filter(path => path.toString.endsWith(".scala"))
        .filterNot(path => SourcePaths.relative(testRoot, path).startsWith("perf/"))
        .toList
    }

  // Entry points a spec launches as a separate JVM: their stdout is the channel the parent spec reads, not test noise.
  private val ChildProcessMains =
    Set(
      "crash/KillRecoveryChild.scala",
      "app/ProcessSpawnerChild.scala",
      "app/SkiaLazinessChild.scala",
      "app/ToolkitSelectionChild.scala",
      "diagnostics/ShutdownBoundChild.scala",
      "perf/FootprintChild.scala",
      "ui/fonts/LogicalFamiliesChild.scala",
      "ui/layout/RowFitAllocationChild.scala",
      "ui/skia/OpenFontFilesChild.scala",
      "ui/skia/RasterCopyPlanAllocationChild.scala",
      "ui/skia/SkiaRenderSurfaceAllocationChild.scala"
    )

  private val DebugSuitePattern         = (raw"\bclass\s+" + "Deb" + "ug" + raw"\w*Sp" + "ec" + raw"\b").r
  private val ConsoleOutputPattern      = ("println" + raw"\s*\(").r
  private val DisabledAnnotationPattern = ("@" + "Ignore").r
  private val DisabledTestCallPattern   = (raw"\b" + "ignore" + raw"\s*\(").r

  private val ThreadSleepPattern = ("Thread" + raw"\.sleep\s*\(").r

  // Each entry is a sleep that is the stimulus or the bound itself, not a wait for something else to happen.
  private val ThreadSleepAllowlist = Map(
    "app/instance/InstanceLockSpec.scala" -> "child JVM parks forever so the lock stays held",
    "diagnostics/ShutdownWatchdogSpec.scala" -> "waits past a bound to see that a disarmed or replaced halt never fires",
    "io/FileChangeWatcherSpec.scala" ->
      "holds the writer's thread up in real time, the stall under test, which TestControl's clock must not see",
    "spellcheck/DictionaryCacheSharingSpec.scala" -> "simulates a slow dictionary build the sharing must not repeat",
    "testkit/StallSampler.scala"                  -> "production default for the injected sleep",
    "testkit/StallSamplerSpec.scala"              -> "yields the sampler thread once its scripted delays run out",
    "testkit/RuntimeShutdownWatch.scala"          -> "the watcher's own sampling interval on a daemon thread",
    "io/MainThreadHandoffSpec.scala"              -> "work that overruns the handoff's start timeout",
    "ui/skia/SkiaLayerHostSpec.scala"             -> "polls a native window's paint, which signals no completion",
    "ui/skia/SkiaLayerRedrawSpec.scala" -> "polls a native window's draws, which signal no completion; and waits to see that none follow",
    "ui/skia/SkiaLayerWindowSpec.scala" -> "polls a native window's paint, which signals no completion"
  )
