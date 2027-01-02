package com.serenity.perf

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import cats.effect.unsafe.IORuntime
import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import com.serenity.session.RevisionHistory
import com.serenity.state.manager.StateManager
import com.serenity.state.models.{AppState, BufferId, Damage, PaneId}
import com.serenity.testkit.StateManagerOwner
import com.serenity.{FramePixels, TestTemp, setBufferForPane}
import org.typelevel.log4cats.noop.NoOpLogger

/** The manuscript opened from disk the way the writer opens it, through the file lane, into a session whose history
  * already holds [[KeptDocuments]] other documents, to its first frame. Unlike `novel.open.first_frame`, which builds
  * the buffer in memory, this goes through everything opening a file starts, so it would show the look for a history
  * the document left behind when moved (#1208) if that ever reached the frame.
  */
private[perf] object NovelOpenFromDiskBenchmarks:

  private val KeptDocuments = 200

  final private class Opening(
      val stateManager: StateManager,
      val frames: LaptopFrameBenchmarks.PersistingFrames,
      val manuscript: Path
  )(using IORuntime):

    def firstFrame(): (AppState, BufferId, FramePixels) =
      val (opened, id) = (for
        arrived <- Deferred[IO, BufferId]
        _ <- stateManager.runtimeLifecycle.observeCommits((_, now) =>
          openedBuffer(now).traverse_(arrived.complete(_).void)
        )
        _     <- stateManager.fileOpener.openFile(manuscript)
        id    <- arrived.get
        state <- stateManager.getCurrentState
        paneId = state.persisted.layout.activeEditorPaneId.getOrElse(PaneId(0))
        _      <- stateManager.setBufferForPane(paneId, id)
        opened <- stateManager.getModel
      yield opened -> id).unsafeRunSync()
      val pixels = frames.render(opened.app, Damage.Everything)
      stateManager.runtimeLifecycle.framePresented(opened.commits).unsafeRunSync()
      (opened.app, id, pixels)

    private def openedBuffer(state: AppState): Option[BufferId] =
      state.persisted.buffers.values.find(_.document.filePath.contains(manuscript)).map(_.id)

    def settle(): Unit = stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()

  /** A fresh session each time, so every opening is the manuscript's first and looks through every kept document. */
  private def opening(window: HeadlessWindow)(using IORuntime, StateManagerOwner): Opening =
    val sessionRoot = TestTemp.directory("novel-open-from-disk")
    val history     = RevisionHistory.create(sessionRoot.resolve(RevisionHistory.DirectoryName), NoOpLogger[IO])
    val documents   = TestTemp.directory("novel-open-from-disk-docs")
    (1 to KeptDocuments).toList
      .traverse_ { index =>
        val bytes = s"Chapter $index".getBytes(StandardCharsets.UTF_8)
        history.versionOnSave(documents.resolve(s"chapter-$index.md"), bytes, "")
      }
      .unsafeRunSync()
    val manuscript        = Files.writeString(documents.resolve("novel.md"), NovelManuscript.markdown)
    val (stateManager, _) = LaptopFrameBenchmarks.stateManagerHolding("", sessionRoot = sessionRoot)
    val fresh =
      Opening(
        stateManager,
        LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches, presentsInto = Some(window)),
        manuscript
      )
    summon[StateManagerOwner].own(Resource.make(IO.unit)(_ => IO.blocking(fresh.settle())))
    fresh

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    // One window for every opening: the row times opening a file, not making the window it shows in.
    val window = HeadlessWindow.laptop()
    List(
      BenchmarkRunner.Benchmark.fresh("novel.open.from_disk.first_frame", 2, 8)(opening(window))(
        verify = fresh =>
          val (state, id, pixels) = fresh.firstFrame()
          assert(
            state.persisted.layout.editorPanes.values.exists(_.bufferId.contains(id)),
            "the manuscript is not in the pane"
          )
          assert(LaptopFrameBenchmarks.hasPixels(pixels), "the first frame drew nothing")
        ,
        run = _.firstFrame()
      )
    )

end NovelOpenFromDiskBenchmarks
