package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.TestTemp
import com.serenity.io.SavedDocument
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Versions are kept off the save that asked for them, one at a time in the order asked, and whatever needs them up to
  * date waits until the ones asked for before it are written.
  */
class VersionKeeperSpec extends AnyFlatSpec with Matchers:

  private val logger = NoOpLogger.impl[IO]

  private def utf8(text: String): Array[Byte] = text.getBytes(StandardCharsets.UTF_8)

  private def text(bytes: Array[Byte]): String = new String(bytes, StandardCharsets.UTF_8)

  private def document(): Path =
    Files.writeString(TestTemp.directory("version-keeper-docs").resolve("chapter.txt"), "")

  private def history(): RevisionHistory =
    RevisionHistory.create(TestTemp.directory("version-keeper").resolve("history"), logger)

  private def savedAs(doc: Path, content: String): SavedDocument =
    SavedDocument(doc, utf8(content), "", content.split(' ').count(_.nonEmpty))

  /** A store whose saves wait on `gate` or fail, to show what the keeper does when writing a version is slow or fails.
    */
  final private class StubStore(onSave: IO[Unit]) extends VersionStore:
    def versionOnSave(document: Path, bytes: Array[Byte], digest: String, words: Option[Int]): IO[Unit] = onSave

    def keep(
      document: Path,
      bytes: Array[Byte],
      digest: String,
      reason: VersionReason,
      name: Option[String],
      words: Option[Int]
    ): IO[Option[Version]] = IO.raiseError(new IllegalStateException("no room for a version"))

    def versionsWithWords(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]] = IO.pure(Nil)
    def read(document: Path, version: Version): IO[Array[Byte]] = IO.pure(Array.emptyByteArray)
    def adoptMoved(document: Path, digest: String): IO[Boolean] = onSave.as(false)

  "Handing a save to the keeper" should "return at once while the version is still being written" in {
    val handedOver = (for
      gate <- Deferred[IO, Unit]
      done <- VersionKeeper
        .resource(StubStore(gate.get), logger, drainFor = 100.millis)
        .use(keeper => List("a", "b", "c").traverse_(name => keeper.saved(savedAs(document(), name))).as(true))
    yield done).timeout(5.seconds).unsafeRunSync()

    handedOver shouldBe true
  }

  it should "never raise what writing the version raised" in {
    val listed = VersionKeeper
      .resource(StubStore(IO.raiseError(new IllegalStateException("disk full"))), logger)
      .use(keeper => keeper.saved(savedAs(document(), "a")) >> keeper.versions(document(), _ => IO.none))
      .timeout(5.seconds)
      .unsafeRunSync()

    listed shouldBe Nil
  }

  "Listing a document's versions" should "include every save handed over before it, newest first" in {
    val doc = document()
    val listed = VersionKeeper
      .resource(history(), logger)
      .use(keeper =>
        List("one", "one two", "one two three").traverse_(content => keeper.saved(savedAs(doc, content))) >>
          keeper.versions(doc, _ => IO.none).flatMap(_.traverse(version => keeper.read(doc, version)))
      )
      .timeout(10.seconds)
      .unsafeRunSync()

    listed.map(text) shouldBe List("one two three", "one two", "one")
  }

  it should "carry the word count each save recorded" in {
    val doc = document()
    val words = VersionKeeper
      .resource(history(), logger)
      .use(keeper =>
        keeper.saved(savedAs(doc, "one two")) >> keeper.saved(savedAs(doc, "one two three")) >>
          keeper.versions(doc, _ => IO.none).map(_.map(_.words))
      )
      .timeout(10.seconds)
      .unsafeRunSync()

    words shouldBe List(Some(3), Some(2))
  }

  "Keeping a version through the keeper" should "come after the saves handed over before it" in {
    val doc = document()
    val reasons = VersionKeeper
      .resource(history(), logger)
      .use(keeper =>
        keeper.saved(savedAs(doc, "saved text")) >>
          keeper.keep(doc, utf8("unsaved text"), VersionReason.BeforeRestore, None, Some(2)) >>
          keeper.versions(doc, _ => IO.none).map(_.map(_.reason))
      )
      .timeout(10.seconds)
      .unsafeRunSync()

    reasons shouldBe List(VersionReason.BeforeRestore, VersionReason.Saved)
  }

  it should "raise the failure to keep it, so a restore can refuse to go ahead" in {
    val outcome = VersionKeeper
      .resource(StubStore(IO.unit), logger)
      .use(keeper => keeper.keep(document(), utf8("unsaved"), VersionReason.BeforeRestore, None, None).attempt)
      .timeout(5.seconds)
      .unsafeRunSync()

    outcome.isLeft shouldBe true
  }

  "Opening a document" should "return at once while looking for a history it left behind" in {
    val handedOver = (for
      gate <- Deferred[IO, Unit]
      done <- VersionKeeper
        .resource(StubStore(gate.get), logger, drainFor = 100.millis)
        .use(keeper => keeper.opened(document(), utf8("text")).as(true))
    yield done).timeout(5.seconds).unsafeRunSync()

    handedOver shouldBe true
  }

  "Opening a document moved outside Serenity" should "list the versions it left behind" in {
    val before = document()
    val after  = before.resolveSibling("chapter-renamed.txt")
    val listed = VersionKeeper
      .resource(history(), logger)
      .use(keeper =>
        keeper.saved(savedAs(before, "first")) >> keeper.saved(savedAs(before, "first second")) >>
          keeper.versions(before, _ => IO.none) >>
          IO.blocking(Files.move(before, after)) >>
          keeper.opened(after, utf8("first second")) >>
          keeper.versions(after, _ => IO.none).flatMap(_.traverse(version => keeper.read(after, version)))
      )
      .timeout(10.seconds)
      .unsafeRunSync()

    listed.map(text) shouldBe List("first second", "first")
  }

  "Releasing the keeper" should "first write the saves still queued" in {
    val doc   = document()
    val store = history()
    val written = (for
      kept <- Ref.of[IO, Int](0)
      counting = new VersionStore:
        def versionOnSave(document: Path, bytes: Array[Byte], digest: String, words: Option[Int]): IO[Unit] =
          IO.sleep(20.millis) >> store.versionOnSave(document, bytes, digest, words) >> kept.update(_ + 1)
        def keep(
          document: Path,
          bytes: Array[Byte],
          digest: String,
          reason: VersionReason,
          name: Option[String],
          words: Option[Int]
        ): IO[Option[Version]] = store.keep(document, bytes, digest, reason, name, words)
        def versionsWithWords(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]] =
          store.versionsWithWords(document, count)
        def read(document: Path, version: Version): IO[Array[Byte]] = store.read(document, version)
        def adoptMoved(document: Path, digest: String): IO[Boolean] = store.adoptMoved(document, digest)
      _     <- VersionKeeper.resource(counting, logger).use(keeper => keeper.saved(savedAs(doc, "last words")))
      count <- kept.get
    yield count).timeout(10.seconds).unsafeRunSync()

    written shouldBe 1
  }

end VersionKeeperSpec
