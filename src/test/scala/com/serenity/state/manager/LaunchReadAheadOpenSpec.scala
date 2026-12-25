package com.serenity.state.manager

import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path}
import java.time.Instant

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.TestTemp
import com.serenity.io.{DocumentPrefetch, FileManager, LocalDocumentStorageProvider}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.Buffer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The open a launch makes takes the file read ahead for it (#2422), and the first open of anything releases a read ahead
  * nobody took.
  */
class LaunchReadAheadOpenSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def settled(name: String, content: String): Path =
    val path = Files.writeString(TestTemp.directory("launch-read-ahead").resolve(name), content)
    Files.setLastModifiedTime(path, FileTime.from(Instant.now().minusSeconds(60)))

  /** What the read ahead hands over, told apart from the file's own text by its content. */
  private def readAhead(path: Path): Buffer =
    val buffer = Buffer.fromString(StateManager.LoadingBufferId, "from the read ahead")
    buffer.copy(document = buffer.document.copy(filePath = Some(path)))

  "Opening the launch file" should "take what was read ahead for it" in {
    val path      = settled("notes.md", "on disk")
    val prefetch  = DocumentPrefetch()
    val opened = for
      _       <- prefetch.start(path, StateManager.LoadingBufferId, IO.pure(readAhead(path)))
      manager <- stateManagerWithFileManager(new FileManager(LocalDocumentStorageProvider(), prefetch))
      _       <- manager.fileOpener.openFile(path)
      state   <- manager.getCurrentState
    yield state.persisted.buffers.values.filter(_.document.filePath.contains(path)).map(_.document.content.collect())
    opened.unsafeRunSync().toList shouldBe List("from the read ahead")
  }

  "Opening another file first" should "stop and drop the launch file's read ahead" in {
    val launch = settled("notes.md", "launch")
    val other  = settled("other.md", "other")
    val program = (Deferred[IO, Unit], Ref.of[IO, Boolean](false)).flatMapN { (gate, stopped) =>
      val prefetch = DocumentPrefetch()
      for
        _ <- prefetch.start(
          launch,
          StateManager.LoadingBufferId,
          (gate.get >> IO.pure(readAhead(launch))).onCancel(stopped.set(true))
        )
        manager <- stateManagerWithFileManager(new FileManager(LocalDocumentStorageProvider(), prefetch))
        _       <- manager.fileOpener.openFile(other)
        cut     <- stopped.get
      yield cut
    }
    program.unsafeRunSync() shouldBe true
  }
