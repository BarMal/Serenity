package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** A document renamed or moved outside Serenity keeps its history (#1208): opened at its new path with no history of
  * its own, it takes over the history whose newest version holds exactly its bytes, when the path that history was kept
  * for no longer exists. A copy, an ambiguous match or a file edited since adopts nothing.
  */
class RevisionHistoryAdoptSpec extends AnyFlatSpec with Matchers:

  private def utf8(text: String): Array[Byte] = text.getBytes(StandardCharsets.UTF_8)

  private def history(): RevisionHistory =
    RevisionHistory.create(TestTemp.directory("revision-history-adopt").resolve("history"), NoOpLogger.impl[IO])

  private def docs(): Path = TestTemp.directory("revision-history-adopt-docs")

  private def savedAt(store: RevisionHistory, path: Path, texts: String*): Unit =
    texts.foreach { text =>
      Files.writeString(path, text)
      store.versionOnSave(path, utf8(text), "", None).unsafeRunSync()
    }

  private def texts(store: RevisionHistory, path: Path): List[String] =
    store
      .versions(path)
      .flatMap(_.traverse(store.read(path, _)))
      .unsafeRunSync()
      .map(new String(_, StandardCharsets.UTF_8))

  private def movedTo(from: Path, to: Path): Unit =
    val _ = Files.move(from, to)

  "A document moved outside Serenity" should "take over the history it left behind" in {
    val (store, dir)    = (history(), docs())
    val (before, after) = (dir.resolve("chapter.md"), dir.resolve("chapter-one.md"))
    savedAt(store, before, "First draft.", "Second draft.")
    movedTo(before, after)

    store.adoptMoved(after, RevisionHistory.sha256(utf8("Second draft."))).unsafeRunSync() shouldBe true

    texts(store, after) shouldBe List("Second draft.", "First draft.")
  }

  it should "keep the adopted history when it is saved again under its new name" in {
    val (store, dir)    = (history(), docs())
    val (before, after) = (dir.resolve("notes.md"), dir.resolve("renamed.md"))
    savedAt(store, before, "Kept.")
    movedTo(before, after)
    store.adoptMoved(after, RevisionHistory.sha256(utf8("Kept."))).unsafeRunSync()

    savedAt(store, after, "Kept, and more.")

    texts(store, after) shouldBe List("Kept, and more.", "Kept.")
  }

  "A copy of a document" should "start a history of its own, leaving the original's where it is" in {
    val (store, dir)     = (history(), docs())
    val (original, copy) = (dir.resolve("original.md"), dir.resolve("copy.md"))
    savedAt(store, original, "Shared text.")
    Files.writeString(copy, "Shared text.")

    store.adoptMoved(copy, RevisionHistory.sha256(utf8("Shared text."))).unsafeRunSync() shouldBe false

    texts(store, copy) shouldBe Nil
    texts(store, original) shouldBe List("Shared text.")
  }

  "Two histories that both match" should "be left alone, as neither can be told to be this document's" in {
    val (store, dir)      = (history(), docs())
    val (one, two, found) = (dir.resolve("one.md"), dir.resolve("two.md"), dir.resolve("found.md"))
    savedAt(store, one, "Same words.")
    savedAt(store, two, "Same words.")
    Files.delete(one)
    Files.delete(two)
    Files.writeString(found, "Same words.")

    store.adoptMoved(found, RevisionHistory.sha256(utf8("Same words."))).unsafeRunSync() shouldBe false
  }

  "A document moved and then edited outside Serenity" should "adopt nothing and start afresh" in {
    val (store, dir)    = (history(), docs())
    val (before, after) = (dir.resolve("draft.md"), dir.resolve("draft-moved.md"))
    savedAt(store, before, "Saved text.")
    movedTo(before, after)
    Files.writeString(after, "Saved text, edited elsewhere.")

    store.adoptMoved(after, RevisionHistory.sha256(utf8("Saved text, edited elsewhere."))).unsafeRunSync() shouldBe
      false
    texts(store, after) shouldBe Nil
  }

  "A document with a history of its own" should "keep it, whatever else matches" in {
    val (store, dir) = (history(), docs())
    val (gone, here) = (dir.resolve("gone.md"), dir.resolve("here.md"))
    savedAt(store, gone, "Same.")
    Files.delete(gone)
    savedAt(store, here, "Same.")

    store.adoptMoved(here, RevisionHistory.sha256(utf8("Same."))).unsafeRunSync() shouldBe false
    texts(store, here) shouldBe List("Same.")
  }

end RevisionHistoryAdoptSpec
