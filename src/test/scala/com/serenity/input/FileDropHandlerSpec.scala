package com.serenity.input

import java.nio.file.{Path, Paths}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The window's drop port (#2660), in the shape a window system delivers a drop: it begins, then completes with its
  * whole batch of paths.
  */
class FileDropHandlerSpec extends AnyFlatSpec with Matchers:

  private val directory = Paths.get(System.getProperty("java.io.tmpdir"))
  private val notes     = directory.resolve("notes.md")
  private val draft     = directory.resolve("draft.md")

  final private class Recorder:
    private val dropped: Ref[IO, List[List[Path]]] = Ref.unsafe(Nil)
    private val offered: Ref[IO, List[String]]     = Ref.unsafe(Nil)

    val handler: FileDropHandler =
      FileDropHandler(
        onDropped = paths => dropped.update(_ :+ paths).unsafeRunSync(),
        log = description => offered.update(_ :+ description).unsafeRunSync()
      )

    def droppedBatches: List[List[Path]] = dropped.get.unsafeRunSync()
    def offerLog: List[String]           = offered.get.unsafeRunSync()

  "began" should "log what the drag offers, once" in {
    val recorder = Recorder()

    recorder.handler.began("Drag offers: text/uri-list")

    recorder.offerLog shouldBe List("Drag offers: text/uri-list")
    recorder.droppedBatches shouldBe Nil
  }

  "completed" should "pass the drop's whole batch on once and report the drop as taken" in {
    val recorder = Recorder()

    recorder.handler.completed(List(notes, draft)) shouldBe true
    recorder.droppedBatches shouldBe List(List(notes, draft))
  }

  it should "report a drop with no paths as not taken, and pass nothing on" in {
    val recorder = Recorder()

    recorder.handler.completed(Nil) shouldBe false
    recorder.droppedBatches shouldBe Nil
  }

  it should "log how a drop ended, with its files" in {
    val recorder = Recorder()

    val _ = recorder.handler.completed(List(notes, draft))

    recorder.offerLog shouldBe List(s"Drop ended with 2 files: $notes, $draft")
  }

  // A drag that leaves the window ends the same way as a drop whose file list came too late (SDL's Wayland data device).
  it should "log a drop that ended with no files, naming both ways it can" in {
    val recorder = Recorder()

    val _ = recorder.handler.completed(Nil)

    recorder.offerLog shouldBe List(
      "Drop ended with no files: the drag left the window, or the file manager sent no list in time"
    )
  }

  it should "open two separate drops of the same file" in {
    val recorder = Recorder()

    recorder.handler.completed(List(notes)) shouldBe true
    recorder.handler.completed(List(notes)) shouldBe true
    recorder.droppedBatches shouldBe List(List(notes), List(notes))
  }
