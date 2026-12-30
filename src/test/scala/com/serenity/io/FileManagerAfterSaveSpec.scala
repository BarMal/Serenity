package com.serenity.io

import java.nio.file.Files

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.{BufferId, CursorPosition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A save tells whoever keeps versions what it wrote, and nothing that listener does can undo or fail the save. */
class FileManagerAfterSaveSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def draft() =
    Files.writeString(TestTemp.directory("file-manager-after-save").resolve("draft.txt"), "one")

  "A save" should "hand over exactly the bytes it wrote and the words they were written from" in {
    val path = draft()
    val heard = (for
      seen <- Ref.of[IO, List[SavedDocument]](Nil)
      manager = FileManager(LocalDocumentStorageProvider(), saved => seen.update(saved :: _))
      opened <- manager.loadFile(path, BufferId(1))
      _      <- manager.saveBuffer(opened.withEditedContent(Rope("one two three"), List(CursorPosition(0, 13))))
      all    <- seen.get
    yield all).unsafeRunSync()

    heard.map(saved => (saved.path, saved.bytes.toList, saved.words)) shouldBe
      List((path, Files.readAllBytes(path).toList, 3))
  }

  it should "stand when the listener fails" in {
    val path    = draft()
    val manager = FileManager(LocalDocumentStorageProvider(), _ => IO.raiseError(new IllegalStateException("history")))

    val saved = manager
      .loadFile(path, BufferId(1))
      .flatMap(opened => manager.saveBuffer(opened.withEditedContent(Rope("kept"), List(CursorPosition(0, 4)))))
      .unsafeRunSync()

    Files.readString(path) shouldBe "kept"
    saved.document.isDirty shouldBe false
  }

end FileManagerAfterSaveSpec
