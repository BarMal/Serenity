package com.serenity.state.manager

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.keystroke.events.InsertChar
import com.serenity.state.models.AppState
import com.serenity.testkit.{ManualDelayClock, SharedDictionary, TestMeasure}
import com.serenity.{StateManagerTestSupport, TestTemp}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Today's count of words (#3225) waits on the state manager's delay clock: typing only restarts the wait, which ends
  * two seconds into a pause, or five seconds into typing that never pauses. On a clock only the spec advances, a slow
  * runner can neither end a pause early nor count mid-burst.
  */
class WordsTodayStateManagerSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  final private case class Fixture(editor: StateManager, file: Path, clock: ManualDelayClock)

  private def fixture(): Fixture =
    val file = TestTemp.directory("words-today-docs").resolve("chapter.txt")
    Files.writeString(file, "one two")
    val (editor, clock) = (for
      clock <- ManualDelayClock.create
      editor <- acquire(
        StateManager(
          testLogger("WordsTodayStateManagerSpec"),
          sessionRootOverride = Some(TestTemp.directory("words-today")),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor,
          delayClock = clock
        )
      )
      _ <- editor.fileOpener.openFile(file)
      _ <- awaitOpened(editor, file)
    yield (editor, clock)).unsafeRunSync()
    val opened = Fixture(editor, file, clock)
    lastCount(opened, _.contains(2)).unsafeRunSync()
    opened

  private def counted(f: Fixture)(state: AppState): Option[Int] =
    state.persisted.writingDays.get(f.file.toAbsolutePath.normalize.toString).map(_.lastSeen)

  private def lastCount(f: Fixture, settled: Option[Int] => Boolean): IO[Option[Int]] =
    awaitState(f.editor)(state => settled(counted(f)(state))).map(counted(f))

  private def typed(f: Fixture, text: String): IO[Unit] =
    text.toList.traverse_(char => f.editor.applyEvent(InsertChar(char)))

  "Opening a saved document" should "count its words at once, as the day's start" in {
    val f = fixture()

    lastCount(f, _.isDefined).unsafeRunSync() shouldBe Some(2)
  }

  "Typing" should "be counted only once the delay clock has passed two seconds of pause" in {
    val f = fixture()
    // The caret opens at the start of the file, so this makes "three one two".
    typed(f, "three ").unsafeRunSync()
    // Real time passing cannot end the pause: only the spec moves this clock.
    IO.sleep(300.millis).unsafeRunSync()
    f.editor.getCurrentState.map(counted(f)).unsafeRunSync() shouldBe Some(2)

    f.clock.advance(2.seconds).unsafeRunSync()

    lastCount(f, _.contains(3)).unsafeRunSync() shouldBe Some(3)
  }

  it should "be counted within five seconds of the clock when it never pauses for two" in {
    val f = fixture()

    (1 to 5).toList.traverse_(_ => typed(f, "x ") >> f.clock.advance(1.second)).unsafeRunSync()

    lastCount(f, _.exists(_ > 2)).unsafeRunSync().exists(_ > 2) shouldBe true
  }

end WordsTodayStateManagerSpec
