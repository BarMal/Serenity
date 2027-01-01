package com.serenity

import java.io.IOException

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.CommandRegistry
import com.serenity.config.AppConfig
import com.serenity.io.{FileDialog, FileDialogUnavailable}
import com.serenity.keystroke.events.{OpenFile, SaveAsFile}
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A window whose system dialog cannot be shown at all (an SDL session with neither the portal nor zenity, #2380) gets
  * the in-app form, as a window with no system dialog does; any other failure still says the dialog failed.
  */
class FileDialogUnavailableSpec extends AnyFlatSpec with Matchers with Eventually with StateManagerTestSupport:

  override given patienceConfig: PatienceConfig =
    PatienceConfig(timeout = org.scalatest.time.Span(20, org.scalatest.time.Seconds))

  private def failingWith(error: Throwable): FileDialog =
    FileDialog(
      "a test dialog",
      chooseOpenFile = _ => IO.raiseError(error),
      chooseSaveFile = (_, _) => IO.raiseError(error),
      chooseFolder = _ => IO.raiseError(error)
    )

  private val unavailable = failingWith(FileDialogUnavailable("no portal or zenity"))

  private def managerWith(dialog: FileDialog): StateManager =
    createStateManager("FileDialogUnavailableSpec", fileDialog = Some(dialog), initialConfig = AppConfig.default)

  private def workflowOf(manager: StateManager): Option[FileWorkflowState] =
    manager.getCurrentState.unsafeRunSync().topModal.flatMap {
      _.modal match
        case Modal.FileWorkflow(workflow) => Some(workflow)
        case _                            => None
    }

  private def visibleNotices(manager: StateManager): List[String] =
    NoticeReducer.visible(manager.getCurrentState.unsafeRunSync()).map(_.message)

  "Open" should "show the in-app open form when the system dialog is unavailable" in {
    val manager = managerWith(unavailable)
    manager.applyEvent(OpenFile).unsafeRunSync()

    eventually(workflowOf(manager).fold(fail("no file workflow"))(_ shouldBe a[OpenFileWorkflowState]))
    visibleNotices(manager) shouldBe Nil
  }

  "Open Folder" should "show the in-app folder form when the system dialog is unavailable" in {
    val manager = managerWith(unavailable)
    manager
      .executeCommand(CommandRegistry.default.findCommand("open-folder").getOrElse(fail("no open-folder")))
      .unsafeRunSync()

    eventually(workflowOf(manager).fold(fail("no file workflow"))(_ shouldBe a[OpenFolderFileWorkflowState]))
    visibleNotices(manager) shouldBe Nil
  }

  "Save As" should "show the in-app save form when the system dialog is unavailable" in {
    val manager = managerWith(unavailable)
    manager.applyEvent(SaveAsFile).unsafeRunSync()

    eventually(workflowOf(manager).fold(fail("no file workflow"))(_ shouldBe a[SaveAsFileWorkflowState]))
    visibleNotices(manager) shouldBe Nil
  }

  // Swing's dialogs never report themselves unavailable, so a host that has one keeps exactly this behaviour.
  "A system dialog that fails for any other reason" should "still say so, and open no form in its place" in {
    val manager = managerWith(failingWith(IOException("no display")))
    manager.applyEvent(OpenFile).unsafeRunSync()

    eventually(visibleNotices(manager) shouldBe List("Couldn't show the file dialog: no display."))
    workflowOf(manager) shouldBe None
  }

  "FileDialogUnavailable" should "carry why the dialog could not be shown" in {
    FileDialogUnavailable("no portal or zenity").getMessage shouldBe "no portal or zenity"
  }
