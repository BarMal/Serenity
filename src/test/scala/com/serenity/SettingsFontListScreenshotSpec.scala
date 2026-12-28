package com.serenity

import java.nio.file.Path

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.fonts.FontFamilyCatalog
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.skia.SkiaFontCatalogue
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Code Font and UI Font pickers through the real GUI renderer, listing the families the frontend published. With
  * `FONT_LIST_SCREENSHOTS_DIR=<dir>` set, the pickers are also painted from the AWT list (what the GUI listed before it
  * listed Skia's) and from Skia's, and written there as PNGs for comparison; the assertions hold either way.
  */
class SettingsFontListScreenshotSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val directory = sys.env.get("FONT_LIST_SCREENSHOTS_DIR").map(Path.of(_))

  private val own = FontFamilyCatalog(
    monospace = List("Mono Alpha", "Mono Beta"),
    text = List("Serif Alpha"),
    ui = List("Sans Alpha", "Sans Beta")
  )

  private def pickerFrame(catalogue: FontFamilyCatalog, rowsDown: Int, name: String): ScenarioFrame =
    val environment = UiScenarioEnvironment(viewport = ViewportSize(120, 40), themeName = "dark")
    val driver =
      acquire(UiScenarioDriver.create("font-list", environment, artifactDirectory = directory)).unsafeRunSync()
    driver
      .updateState(state =>
        state
          .copy(runtime = state.runtime.copy(capabilities = state.runtime.capabilities.copy(fontFamilies = catalogue)))
      )
      .unsafeRunSync()
    driver.dispatch(ToggleCommandRunner).unsafeRunSync()
    "typography".foreach(char => driver.dispatch(InsertChar(char)).unsafeRunSync())
    driver.dispatch(Enter).unsafeRunSync()
    List.fill(rowsDown)(MoveDown).foreach(event => driver.dispatch(event).unsafeRunSync())
    driver.dispatch(Enter).unsafeRunSync()
    driver.dispatch(Enter).unsafeRunSync()
    driver.renderFrame(name).unsafeRunSync()

  "The code font picker" should "list the families the frontend published" in {
    val drawn = pickerFrame(own, rowsDown = 1, "own-code-font").evidence.drawnText.map(_.text)

    drawn should contain allOf ("Mono Alpha", "Mono Beta")
  }

  "The UI font picker" should "list the families the frontend published" in {
    val drawn = pickerFrame(own, rowsDown = 2, "own-ui-font").evidence.drawnText.map(_.text)

    drawn should contain allOf ("Sans Alpha", "Sans Beta")
  }

  "The pickers before and after the GUI lists Skia's families" should "paint a surface each" in
    directory.foreach { _ =>
      for
        (label, catalogue) <- List("before" -> FontFamilyCatalog.system, "after" -> SkiaFontCatalogue.catalogue)
        (role, rowsDown)   <- List("code" -> 1, "ui" -> 2)
      do pickerFrame(catalogue, rowsDown, s"$label-$role-font").evidence.surfaceRects should not be empty
    }
