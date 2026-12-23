package com.serenity.input

import com.serenity.state.models.{Notice, NoticeLevel, NoticeTopic}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ClipboardFailureSpec extends AnyFlatSpec with Matchers:

  private val toolFailed  = ClipboardFailure.ToolFailed("xclip", "exited with status 1")
  private val unavailable = ClipboardFailure.SystemUnavailable("no display")

  "A failed copy" should "say the text was kept inside Serenity, and why" in {
    ClipboardFailure.copyNotice(toolFailed) shouldBe Notice(
      NoticeLevel.Warning,
      "Copied inside Serenity only: xclip exited with status 1.",
      topic = Some(NoticeTopic.Clipboard)
    )
    ClipboardFailure.copyNotice(unavailable).message shouldBe
      "Copied inside Serenity only: the system clipboard is unavailable (no display)."
  }

  it should "name the packages to install when no clipboard tool was found" in {
    ClipboardFailure.copyNotice(ClipboardFailure.NoTool).message shouldBe
      "Copied inside Serenity only: no clipboard tool was found. Install wl-clipboard, xclip or xsel to copy " +
      "to other apps."
  }

  "A failed paste" should "say it pasted what was last copied in Serenity, and why" in {
    ClipboardFailure.pasteNotice(toolFailed) shouldBe Notice(
      NoticeLevel.Warning,
      "Pasted what was last copied in Serenity: xclip exited with status 1.",
      topic = Some(NoticeTopic.Clipboard)
    )
    ClipboardFailure.pasteNotice(ClipboardFailure.NoTool).message shouldBe
      "Pasted what was last copied in Serenity: no clipboard tool was found. Install wl-clipboard, xclip or xsel " +
      "to paste from other apps."
  }

  "A copy too large for the terminal" should "say so" in {
    ClipboardFailure.copyNotice(ClipboardFailure.TooLargeForTerminal).message shouldBe
      "Copied inside Serenity only: the text is too large to send to your terminal's clipboard."
  }
