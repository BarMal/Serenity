package com.serenity.command

import com.serenity.config.{AppMode, HotkeyConfig}
import com.serenity.state.models.{EditingContext, Focus, PaneId, Shell}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1999: one command puts the window into borderless full screen or takes it out, on the platform's own key. */
class FullScreenCommandSpec extends AnyFlatSpec with Matchers:

  private val registry = CommandRegistry.withToggleUI

  private def toggle: Command =
    registry.findCommand("toggle-full-screen").getOrElse(fail("missing command toggle-full-screen"))

  private def context(mode: AppMode, shell: Shell): EditingContext =
    EditingContext(mode, buffer = None, shell = shell, focus = Focus.EditorPane(PaneId(0)))

  "The full-screen command" should "toggle full screen from the palette" in {
    toggle.intent shouldBe CommandIntent.View(ViewIntent.ToggleFullScreen)
    toggle.label shouldBe "Toggle Full Screen"
  }

  it should "be offered in every mode of the GUI and not in the terminal, which has no window to fill" in {
    AppMode.values.foreach { mode =>
      toggle.scope.admits(context(mode, Shell.Gui)) shouldBe true
      toggle.scope.admits(context(mode, Shell.Tui)) shouldBe false
    }
  }

  it should "sit on F11 on Linux and Windows and on Ctrl+Cmd+F on macOS" in {
    def keys(osName: String): List[String] =
      HotkeyConfig.defaultCommandBindingsFor(osName).getOrElse("toggle-full-screen", Nil).map(_.render)

    keys("Linux") shouldBe List("f11")
    keys("Windows 11") shouldBe List("f11")
    keys("Mac OS X") shouldBe List("ctrl+meta+f")
  }

  it should "clash with no other default on any platform" in {
    List("Linux", "Windows 11", "Mac OS X").foreach { osName =>
      HotkeyConfig.validate(HotkeyConfig.forOs(osName)) shouldBe Right(())
    }
  }
