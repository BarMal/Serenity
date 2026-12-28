package com.serenity.input

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** X11's and Wayland's primary selection (#3143): what selecting text copies and a middle click pastes, beside the
  * clipboard and never in its place.
  */
class PrimarySelectionStrategySpec extends AnyFlatSpec with Matchers:

  "Each X11 and Wayland clipboard tool" should "reach the primary selection with its own commands" in {
    ExternalClipboardTool.WlClipboard.primaryCommands shouldBe
      Some(ClipboardCommands(List("wl-copy", "--primary"), List("wl-paste", "--primary", "-n")))
    ExternalClipboardTool.Xclip.primaryCommands shouldBe
      Some(ClipboardCommands(List("xclip", "-selection", "primary"), List("xclip", "-selection", "primary", "-o")))
    ExternalClipboardTool.Xsel.primaryCommands shouldBe
      Some(ClipboardCommands(List("xsel", "--primary", "--input"), List("xsel", "--primary", "--output")))
  }

  "pbcopy" should "have no primary selection, as macOS has none" in {
    ExternalClipboardTool.Pbcopy.primaryCommands shouldBe None
  }

  "ClipboardStrategy.primaryFor" should "use the session's clipboard tool when it has a primary selection" in
    List(ExternalClipboardTool.WlClipboard, ExternalClipboardTool.Xclip, ExternalClipboardTool.Xsel).foreach { tool =>
      ClipboardStrategy.primaryFor(ClipboardStrategy.ExternalTool(tool)) shouldBe
        Some(ClipboardStrategy.ExternalTool(tool))
    }

  it should "keep the primary selection inside Serenity on a desktop with no clipboard tool" in {
    ClipboardStrategy.primaryFor(ClipboardStrategy.InProcess) shouldBe Some(ClipboardStrategy.InProcess)
  }

  it should "have none on macOS and Windows" in {
    ClipboardStrategy.primaryFor(ClipboardStrategy.ExternalTool(ExternalClipboardTool.Pbcopy)) shouldBe
      None
    List("Mac OS X", "Windows 11").foreach { osName =>
      withClue(s"$osName: ") {
        ClipboardStrategy.primaryFor(
          ClipboardStrategy.forHost(ClipboardHost.Window, osName, Map.empty, _ => true)
        ) shouldBe None
      }
    }
  }

  it should "use the window system's own when the clipboard is the window system's" in {
    ClipboardStrategy.primaryFor(ClipboardStrategy.Host) shouldBe Some(ClipboardStrategy.Host)
  }

  it should "go with the clipboard to the window system on a Linux desktop with no clipboard tool" in {
    val clipboard = ClipboardStrategy.forHost(
      ClipboardHost.Window,
      "Linux",
      Map("XDG_SESSION_TYPE" -> "x11", "DISPLAY" -> ":0"),
      isOnPath = _ => false,
      windowHasClipboard = true
    )
    clipboard shouldBe ClipboardStrategy.Host
    ClipboardStrategy.primaryFor(clipboard) shouldBe Some(ClipboardStrategy.Host)
  }

  it should "have none for a terminal, whose own emulator keeps the primary selection" in {
    ClipboardStrategy.primaryFor(ClipboardStrategy.Osc52) shouldBe None
  }

  "ExternalToolClipboard.primary" should "read and write through the tool's primary-selection commands" in {
    val calls = Ref.unsafe[IO, List[(List[String], Option[String])]](Nil)
    val runner: ExternalToolClipboard.ProcessRunner = (command, _, stdin) =>
      calls.update(_ :+ (command -> stdin)).as(ExternalToolClipboard.ProcessOutput(0, "selected"))
    val primary = ExternalToolClipboard.primary(ExternalClipboardTool.Xsel, runner).getOrElse(fail("no primary"))

    (primary.writeText("chosen") >> primary.readText).unsafeRunSync() shouldBe Right(Some("selected"))
    calls.get.unsafeRunSync() shouldBe List(
      List("xsel", "--primary", "--input")  -> Some("chosen"),
      List("xsel", "--primary", "--output") -> None
    )
  }

  it should "be absent for a tool with no primary selection" in {
    val runner: ExternalToolClipboard.ProcessRunner = (_, _, _) => IO.pure(ExternalToolClipboard.ProcessOutput(0, ""))
    ExternalToolClipboard.primary(ExternalClipboardTool.Pbcopy, runner) shouldBe None
  }
