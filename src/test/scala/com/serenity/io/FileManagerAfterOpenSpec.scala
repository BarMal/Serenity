package com.serenity.io

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import com.serenity.rope.Balance
import com.serenity.state.models.BufferId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Opening a document tells whoever keeps versions what it held, so a document moved outside Serenity can find the
  * history it left behind; loads that are not the writer opening a document (a reload, a recovery copy) say nothing.
  */
class FileManagerAfterOpenSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def draft(): Path =
    Files.writeString(TestTemp.directory("file-manager-after-open").resolve("draft.txt"), "opened text")

  private def listening(seen: Ref[IO, List[(Path, List[Byte])]]): FileManager =
    FileManager(LocalDocumentStorageProvider(), _ => IO.unit, (path, bytes) => seen.update((path, bytes.toList) :: _))

  "Opening a document" should "hand over its path and exactly the bytes it held" in {
    val path = draft()
    val heard = (for
      seen <- Ref.of[IO, List[(Path, List[Byte])]](Nil)
      _    <- listening(seen).openFile(path, BufferId(1))
      all  <- seen.get
    yield all).unsafeRunSync()

    heard shouldBe List((path, Files.readAllBytes(path).toList))
  }

  it should "stand when the listener fails" in {
    val path = draft()
    val manager =
      FileManager(LocalDocumentStorageProvider(), _ => IO.unit, (_, _) => IO.raiseError(new IllegalStateException("x")))

    manager.openFile(path, BufferId(1)).unsafeRunSync().document.content.collect() shouldBe "opened text"
  }

  "Loading a document for any other reason" should "say nothing" in {
    val path = draft()
    val heard = (for
      seen <- Ref.of[IO, List[(Path, List[Byte])]](Nil)
      _    <- listening(seen).loadFile(path, BufferId(1))
      all  <- seen.get
    yield all).unsafeRunSync()

    heard shouldBe Nil
  }

end FileManagerAfterOpenSpec
