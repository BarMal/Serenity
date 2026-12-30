package com.serenity.ui.sdl

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.io.FileDialogUnavailable
import com.serenity.testkit.SdlNativeTest
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** SDL's file dialogs against the real library. Only the path where SDL cannot show one is checked here: a dialog that
  * does appear waits for a person. Run with `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlFileDialogsNativeSpec extends AnyFlatSpec with Matchers:

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  "An SDL file dialog" should "say it is unavailable, so the in-app form is offered, when SDL has no way to show one" taggedAs SdlNativeTest in {
    // The driver hint is read only on Linux; elsewhere a real dialog would open and wait.
    assume(System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("linux"))
    // A driver SDL does not know leaves it none to use. The hint stays set: no later spec in the suite shows a dialog.
    sdl.setHint("SDL_FILE_DIALOG_DRIVER", "none") shouldBe Right(())
    val outcome = SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("file dialog spec", 320, 240, Some("offscreen")))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use(window =>
        val dialogs = SdlFileDialogs(window)
        dialogs.description shouldBe SdlFileDialogs.Description
        List(dialogs.chooseOpenFile(None), dialogs.chooseSaveFile(None, Some("a.txt")), dialogs.chooseFolder(None))
          .traverse(_.attempt)
      )
      .timeout(30.seconds)
      .unsafeRunSync()
    all(outcome) should matchPattern { case Left(FileDialogUnavailable(reason)) if reason.nonEmpty => }
    sdl.dialogCallback.requests.waiting shouldBe 0
  }
