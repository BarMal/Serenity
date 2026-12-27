package com.serenity

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.io.SettledClock
import com.serenity.session.SessionManager
import com.serenity.state.models.*
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The start page shows four facts about the saved session -- its recent files and folders, the file it would resume
  * and how many documents hold unsaved changes. They come from the decoded session alone, without restoring it, and
  * must be exactly what a restore would have shown (#2422).
  */
class StartPageSummarySpec extends AnyFlatSpec with Matchers with OptionValues with StateManagerTestSupport:

  final private case class Facts(recentFiles: List[Path], recentFolders: List[Path], resumes: String, unsaved: Int)

  private def managerAt(root: Path): SessionManager =
    SessionManager(
      root,
      AppThemeManager.create,
      testLogger("StartPageSummarySpec"),
      SessionManager.SessionPolicy.interactive,
      clock = SettledClock.aMinuteAhead
    )

  private def viaRestore(root: Path): IO[Option[Facts]] =
    managerAt(root)
      .loadSession()
      .map(_.map { state =>
        Facts(
          state.persisted.recentFiles,
          state.persisted.recentFolders,
          StartupPageContent.sessionResumeIdentifier(state),
          StartupPageContent.sessionUnsavedCount(state)
        )
      })

  private def viaSummary(root: Path): IO[Option[Facts]] =
    managerAt(root).currentSessionSummary.map(
      _.map(summary =>
        Facts(summary.recentFiles, summary.recentFolders, summary.resumeIdentifier, summary.unsavedCount)
      )
    )

  private def sessionFile(root: Path): Path = root.resolve("sessions").resolve("session.json")

  private def entries(directory: Path): List[String] =
    val stream = Files.list(directory)
    try stream.iterator.asScala.map(_.getFileName.toString).toList.sorted
    finally stream.close()

  private def file(work: Path, name: String, text: String): Path =
    Files.writeString(work.resolve(name), text)

  private def onDisk(id: Int, path: Path, text: String, dirty: Boolean = false): Buffer =
    val buffer = Buffer.fromFile(BufferId(id), path, text)
    buffer.copy(document = buffer.document.copy(isDirty = dirty))

  private def untitled(id: Int, text: String): Buffer =
    val buffer = Buffer.fromString(BufferId(id), text)
    buffer.copy(document = buffer.document.copy(isDirty = text.nonEmpty, isNewEmpty = text.isEmpty))

  private def stateWith(buffers: List[Buffer], active: Option[Int], recentFiles: List[Path] = Nil): AppState =
    val initial = AppState.initial(com.serenity.config.AppConfig.conventional)
    val layout  = initial.persisted.layout
    val paneId  = layout.activeEditorPaneId.value
    val pane    = layout.editorPanes(paneId).copy(bufferId = active.map(BufferId(_)))
    initial.copy(persisted =
      initial.persisted.copy(
        buffers = buffers.map(buffer => buffer.id -> buffer).toMap,
        bufferOrder = buffers.map(_.id),
        layout = layout.copy(editorPanes = layout.editorPanes + (paneId -> pane)),
        recentFiles = recentFiles,
        recentFolders = recentFiles.flatMap(path => Option(path.getParent)).distinct
      )
    )

  /** A session saved from `state`, with its files under `work`; `afterSave` then changes what is on disk. */
  private def saved(persistUnsaved: Boolean = true)(build: Path => AppState)(afterSave: Path => Unit = _ => ()) =
    for
      root <- IO.blocking(TestTemp.directory("start-page-summary"))
      work <- IO.blocking(Files.createDirectories(root.resolve("work")))
      _    <- managerAt(root).saveSession(build(work), persistUnsaved)
      _    <- IO.blocking(afterSave(work))
    yield root

  private def bothAgree(root: IO[Path]) =
    val program = for
      sessionRoot <- root
      summary     <- viaSummary(sessionRoot)
      restored    <- viaRestore(sessionRoot)
    yield
      summary shouldBe restored
      summary

    program.unsafeRunSync()

  "A start page summary" should "match the restore for clean files, the active one resumed" in {
    val summary = bothAgree(saved() { work =>
      val notes = file(work, "Notes.md", "notes")
      val code  = file(work, "Main.scala", "object Main")
      stateWith(List(onDisk(0, notes, "notes"), onDisk(1, code, "object Main")), active = Some(1), List(code, notes))
    }())
    summary.value.resumes shouldBe "Main.scala"
    summary.value.unsaved shouldBe 0
  }

  it should "match the restore for unsaved edits kept in the session" in {
    val summary = bothAgree(saved() { work =>
      val notes = file(work, "Notes.md", "notes")
      stateWith(List(onDisk(0, notes, "notes, edited", dirty = true), untitled(1, "a draft")), active = Some(0))
    }())
    summary.value.unsaved shouldBe 2
  }

  it should "match the restore when the active pane shows an untitled document" in {
    val summary = bothAgree(saved() { work =>
      val notes = file(work, "Notes.md", "notes")
      stateWith(List(untitled(0, "a draft"), onDisk(1, notes, "notes")), active = Some(0))
    }())
    summary.value.resumes shouldBe "Notes.md"
  }

  it should "match the restore for an empty untitled document and a hidden one" in
    bothAgree(saved() { work =>
      val notes = file(work, "Notes.md", "notes")
      stateWith(List(untitled(0, ""), onDisk(1, notes, "notes").copy(hidden = true)), active = Some(0))
    }())

  it should "match the restore for a file deleted since the session was saved" in
    bothAgree(saved() { work =>
      val notes = file(work, "Notes.md", "notes")
      stateWith(List(onDisk(0, notes, "notes")), active = Some(0), List(notes))
    }(work => Files.delete(work.resolve("Notes.md"))))

  it should "match the restore for edits the session did not keep, with the file present and with it deleted" in {
    def editedUnkept(deleteAfter: Boolean) =
      saved(persistUnsaved = false) { work =>
        val notes = file(work, "Notes.md", "notes")
        stateWith(List(onDisk(0, notes, "notes, edited", dirty = true)), active = Some(0))
      }(work => if deleteAfter then Files.delete(work.resolve("Notes.md")))

    bothAgree(editedUnkept(deleteAfter = false))
    bothAgree(editedUnkept(deleteAfter = true))
  }

  it should "be absent, like the restore, when there is no saved session" in {
    bothAgree(IO.blocking(TestTemp.directory("start-page-summary-none"))) shouldBe None
  }

  // Showing the start page is not resuming the session; only a resume stamps it opened (owner, #2618).
  it should "leave the session's opened and updated stamps, and which session is current, as they were" in {
    def index(root: Path) = IO.blocking(Files.readString(root.resolve("session-index.json")))
    val program = for
      root   <- saved()(work => stateWith(List(onDisk(0, file(work, "Notes.md", "notes"), "notes")), Some(0)))()
      before <- index(root)
      _      <- viaSummary(root)
      after  <- index(root)
    yield after shouldBe before

    program.unsafeRunSync()
  }

  "resuming the session after the start page summed it up" should "stamp it opened" in {
    val program = for
      root  <- saved()(work => stateWith(List(onDisk(0, file(work, "Notes.md", "notes"), "notes")), Some(0)))()
      _     <- viaSummary(root)
      _     <- viaRestore(root)
      after <- managerAt(root).listSessions()
    yield after.head.lastOpenedAtEpochMillis shouldBe defined

    program.unsafeRunSync()
  }

  it should "set a session aside exactly when restoring it would" in {
    def broken =
      saved()(work => stateWith(List(onDisk(0, file(work, "Notes.md", "notes"), "notes")), Some(0)))().flatTap(root =>
        IO.blocking {
          val json = Files.readString(sessionFile(root))
          Files.writeString(
            sessionFile(root),
            json.replaceFirst("\"recentFiles\"\\s*:\\s*\\[", "\"recentFiles\":[\"bad\\\\u0000\",")
          )
        }
      )

    val program = for
      summaryRoot <- broken
      restoreRoot <- broken
      summary     <- viaSummary(summaryRoot)
      restored    <- viaRestore(restoreRoot)
      summaryLeft <- IO.blocking(entries(summaryRoot.resolve("sessions")).map(_.replaceAll("-\\d+", "")))
      restoreLeft <- IO.blocking(entries(restoreRoot.resolve("sessions")).map(_.replaceAll("-\\d+", "")))
    yield
      restored shouldBe None
      summary shouldBe None
      summaryLeft shouldBe restoreLeft
      summaryLeft should not contain "session.json"

    program.unsafeRunSync()
  }
