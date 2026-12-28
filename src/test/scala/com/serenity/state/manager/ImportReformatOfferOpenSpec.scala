package com.serenity.state.manager

import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.io.FileManager
import com.serenity.rope.Balance
import com.serenity.session.{SessionManager, SessionPersistence, SessionSaveTrigger}
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** The offer to reformat imported headings (#2628) is made when a file is opened from disk, once for that opening:
  * reloading the open document does not ask again.
  */
class ImportReformatOfferOpenSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  final private class NoSessionSaves
      extends SessionPersistence(
        SessionManager.create(
          TestTemp.directory("import-offer-session"),
          AppThemeManager.create,
          NoOpLogger.impl[IO],
          SessionManager.SessionPolicy()
        ),
        SessionManager.SessionPolicy()
      ):
    override def maybeSaveSession(appState: AppState, trigger: SessionSaveTrigger): IO[Unit] = IO.unit

  final private class Harness(val state: IO[AppState], val persistence: StateManagerFilePersistence):
    def questions: List[Notice] = NoticeReducer.visible(state.unsafeRunSync()).filter(_.prompt.isDefined)

  private def harness: Harness =
    val modelRef   = ModelViews.modelOf(AppState.initial).unsafeRunSync()
    val stateRef   = ModelViews.appRef(modelRef)
    val operations = acquire(StateManagerOperationBoundary.create(modelRef, NoOpLogger.impl[IO])).unsafeRunSync()
    new Harness(
      stateRef.get,
      new StateManagerFilePersistence(
        stateRef.get,
        (next, fallback) => operations.dispatcher.ensureOn(operations.modelCommit.commitState(next, fallback)),
        new FileManager(),
        new NoSessionSaves,
        NoOpLogger.impl[IO],
        LspEffectQueue.create.unsafeRunSync(),
        operations.fileLanes,
        _ => IO.unit,
        TestDiscardedCopies.fresh()
      )
    )

  private def importedRtf: Path =
    val path = TestTemp.file("imported", ".rtf")
    Files.writeString(path, "{\\rtf1\\ansi\\pard\\outlinelevel0\\b Title\\b0\\par\\pard Body text.\\par}")
    path

  "Opening an imported document from disk" should "ask once, and not again when the document is reloaded" in {
    val fixture = harness
    val path    = importedRtf

    fixture.persistence.openFile(path).unsafeRunSync()

    fixture.questions.map(_.message) shouldBe List(
      s"1 heading in ${path.getFileName} keeps the formatting it was imported with, so heading styles don't change it."
    )

    val bufferId = fixture.state.unsafeRunSync().focusedBufferId.getOrElse(fail("expected the document to be open"))
    fixture.persistence.reloadBuffer(bufferId).unsafeRunSync()

    fixture.questions should have size 1
  }
