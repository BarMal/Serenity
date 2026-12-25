package com.serenity.io

import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path}
import java.time.Instant

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.TestTemp
import com.serenity.rope.Balance
import com.serenity.state.models.BufferId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The file a launch opens is read and decoded while the window comes up (#2422). The open then takes that result only
  * if the file is still as it was read, and otherwise reads it as it would have; either way it gets what an open
  * without the read ahead gets.
  */
class DocumentPrefetchSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val launchBuffer = BufferId(-1)

  /** A file whose stamp is old enough to stand in for its content. */
  private def settled(name: String, content: Array[Byte]): Path =
    val path = Files.write(TestTemp.directory("document-prefetch").resolve(name), content)
    Files.setLastModifiedTime(path, FileTime.from(Instant.now().minusSeconds(60)))

  /** Local storage whose opens are counted, each one first waiting for `gate`. */
  private def counted(opens: Ref[IO, Int], gate: IO[Unit] = IO.unit): DocumentStorageProvider =
    val local = LocalDocumentStorageProvider()
    local.copy(open = location => opens.update(_ + 1) >> gate >> local.open(location))

  private def withManager[A](gate: IO[Unit] = IO.unit)(use: (FileManager, Ref[IO, Int]) => IO[A]): A =
    Ref
      .of[IO, Int](0)
      .flatMap(opens => use(new FileManager(counted(opens, gate), DocumentPrefetch()), opens))
      .unsafeRunSync()

  "A launch file read ahead" should "give the open the content and revision of an open without it, reading the file once" in {
    val path  = settled("notes.md", "read ahead".getBytes)
    val plain = FileManager().loadFile(path, launchBuffer).unsafeRunSync()
    val (opened, opens) = withManager() { (manager, opens) =>
      manager.prefetch(path, launchBuffer) >> manager.loadFile(path, launchBuffer).product(opens.get)
    }
    (opened.document.content.collect(), opened.document.revision.map(_.value), opens) shouldBe
      ((plain.document.content.collect(), plain.document.revision.map(_.value), 1))
  }

  it should "be read again when the file changed between the read ahead and the open" in {
    val path = settled("notes.md", "first".getBytes)
    val (opened, opens) = withManager() { (manager, opens) =>
      manager.prefetch(path, launchBuffer) >>
        IO.sleep(50.millis) >>
        IO.blocking(Files.write(path, "second, longer".getBytes)) >>
        manager.loadFile(path, launchBuffer).product(opens.get)
    }
    (opened.document.content.collect(), opens) shouldBe (("second, longer", 2))
  }

  it should "be read again when only the modification time moved" in {
    val path = settled("notes.md", "same size".getBytes)
    val (_, opens) = withManager() { (manager, opens) =>
      manager.prefetch(path, launchBuffer) >>
        IO.sleep(50.millis) >>
        IO.blocking(Files.setLastModifiedTime(path, FileTime.from(Instant.now().minusSeconds(30)))) >>
        manager.loadFile(path, launchBuffer).product(opens.get)
    }
    opens shouldBe 2
  }

  it should "report a binary file exactly as an open without it does" in {
    val path  = settled("image.bin", Array[Byte](0, 1, 2, 0, 3))
    val plain = FileManager().loadFile(path, launchBuffer).attempt.unsafeRunSync()
    val ahead = withManager()((manager, _) =>
      manager.prefetch(path, launchBuffer) >> manager.loadFile(path, launchBuffer).attempt
    )
    (plain.left.map(_.getClass), ahead.left.map(_.getClass)) shouldBe
      ((Left(classOf[FileManagerError.BinaryContent]), Left(classOf[FileManagerError.BinaryContent])))
  }

  it should "be joined while still being read, not read a second time" in {
    val path = settled("notes.md", "in flight".getBytes)
    val result = Deferred[IO, Unit].flatMap { gate =>
      Ref.of[IO, Int](0).flatMap { opens =>
        val manager = new FileManager(counted(opens, gate.get), DocumentPrefetch())
        for
          _      <- manager.prefetch(path, launchBuffer)
          open   <- manager.loadFile(path, launchBuffer).start
          _      <- IO.sleep(50.millis) >> gate.complete(())
          opened <- open.joinWithNever
          count  <- opens.get
        yield (opened.document.content.collect(), count)
      }
    }
    result.unsafeRunSync() shouldBe (("in flight", 1))
  }

  it should "be left alone by an open of another file or for another buffer" in {
    val path  = settled("notes.md", "launch".getBytes)
    val other = settled("other.md", "other".getBytes)
    val (contents, opens) = withManager() { (manager, opens) =>
      for
        _         <- manager.prefetch(path, launchBuffer)
        elsewhere <- manager.loadFile(other, launchBuffer)
        another   <- manager.loadFile(path, BufferId(7))
        launch    <- manager.loadFile(path, launchBuffer)
        count     <- opens.get
      yield (List(elsewhere, another, launch).map(_.document.content.collect()), count)
    }
    (contents, opens) shouldBe ((List("other", "launch", "launch"), 3))
  }

  it should "be stopped and dropped when released before anyone asks for it" in {
    val path = settled("notes.md", "never asked for".getBytes)
    val result = (Deferred[IO, Unit], Ref.of[IO, Int](0), Ref.of[IO, Boolean](false)).flatMapN {
      (gate, opens, stopped) =>
        val local = LocalDocumentStorageProvider()
        val storage = local.copy(open =
          location => opens.update(_ + 1) >> (gate.get >> local.open(location)).onCancel(stopped.set(true))
        )
        val manager = new FileManager(storage, DocumentPrefetch())
        for
          _      <- manager.prefetch(path, launchBuffer)
          _      <- IO.sleep(50.millis) >> manager.releasePrefetch
          cut    <- stopped.get
          _      <- gate.complete(())
          opened <- manager.loadFile(path, launchBuffer)
          count  <- opens.get
        yield (cut, opened.document.content.collect(), count)
    }
    result.unsafeRunSync() shouldBe ((true, "never asked for", 2))
  }

  it should "not read ahead a file too young for its stamp to stand in for its content" in {
    val path = Files.write(TestTemp.directory("document-prefetch").resolve("fresh.md"), "just written".getBytes)
    val readAhead =
      withManager()((manager, opens) => manager.prefetch(path, launchBuffer) >> IO.sleep(50.millis) >> opens.get)
    readAhead shouldBe 0
  }
