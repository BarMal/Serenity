package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Each version carries the word count of the text it was saved from, so a listing can say how much longer or shorter
  * it was. Versions kept before counts were recorded are counted the first time they are listed, and only then.
  */
class RevisionHistoryWordsSpec extends AnyFlatSpec with Matchers:

  private def utf8(text: String): Array[Byte] = text.getBytes(StandardCharsets.UTF_8)

  private def fixture(): (Path, RevisionHistory, Path) =
    val at = TestTemp.directory("revision-history-words").resolve("history")
    (
      at,
      RevisionHistory.create(at, NoOpLogger.impl[IO]),
      TestTemp.directory("revision-history-words-docs").resolve("a.md")
    )

  private val noCount: Array[Byte] => IO[Option[Int]] = _ => IO.none

  private def indexOf(at: Path): Path =
    val folders = Files.list(at)
    try folders.findFirst().get().resolve(RevisionHistory.IndexFileName)
    finally folders.close()

  "A version kept on save" should "record the words it was saved with" in {
    val (_, history, doc) = fixture()

    val words = (history.versionOnSave(doc, utf8("three little words"), "", Some(3)) >>
      history.versionsWithWords(doc, noCount)).unsafeRunSync().map(_.words)

    words shouldBe List(Some(3))
  }

  "An index written before counts were recorded" should "still be read" in {
    val (at, history, doc) = fixture()
    history.versionOnSave(doc, utf8("old text"), "", Some(2)).unsafeRunSync()
    val index = indexOf(at)
    Files.writeString(index, Files.readString(index).replace(""","words":2""", ""))

    history.versions(doc).unsafeRunSync().map(_.words) shouldBe List(None)
  }

  "Listing versions with words" should "count a version that has none, once, and keep the count" in {
    val (at, history, doc) = fixture()
    history.versionOnSave(doc, utf8("old text here"), "", Some(3)).unsafeRunSync()
    val index = indexOf(at)
    Files.writeString(index, Files.readString(index).replace(""","words":3""", ""))

    val (first, second, counts) = (for
      counted <- Ref.of[IO, Int](0)
      count = (bytes: Array[Byte]) =>
        counted.update(_ + 1).as(Some(new String(bytes, StandardCharsets.UTF_8).split(' ').length))
      first  <- history.versionsWithWords(doc, count)
      second <- history.versionsWithWords(doc, count)
      times  <- counted.get
    yield (first, second, times)).unsafeRunSync()

    first.map(_.words) shouldBe List(Some(3))
    second.map(_.words) shouldBe List(Some(3))
    counts shouldBe 1
    history.versions(doc).unsafeRunSync().map(_.words) shouldBe List(Some(3))
  }

  it should "leave a version it cannot count without a count" in {
    val (at, history, doc) = fixture()
    history.versionOnSave(doc, utf8("unreadable"), "", Some(1)).unsafeRunSync()
    val index = indexOf(at)
    Files.writeString(index, Files.readString(index).replace(""","words":1""", ""))

    history
      .versionsWithWords(doc, _ => IO.raiseError(new IllegalArgumentException("not a document")))
      .unsafeRunSync()
      .map(_.words) shouldBe List(None)
  }

end RevisionHistoryWordsSpec
