package com.serenity.state.manager

import cats.effect.unsafe.implicits.global
import com.serenity.command.TextDisplayIntent
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.state.models.*
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a click puts the caret (#3297). */
class ClickPlacesCaretSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private val paneSize = ViewportSize(90, 40)
  private val code     = Vector.tabulate(200)(line => s"val value$line = compute($line)").mkString("\n")
  private val prose =
    Vector.tabulate(60)(line => s"Paragraph $line " + "and so the story goes on " * (1 + line % 7)).mkString("\n")

  private val markdown =
    Vector
      .tabulate(60)(line => if line % 5 == 0 then s"## Heading $line" else s"Text *slanted* `code` $line " * 4)
      .mkString("\n")

  private def editor(text: String, language: Option[LanguageId], margins: Boolean, typewriter: Boolean): ClickedEditor =
    val editor = ClickedEditor
      .open(acquire, text, language, paneSize)
      .unsafeRunSync()
    if margins then
      editor.set(TextDisplayIntent.SetTextAreaTopInset(0.10))
      editor.set(TextDisplayIntent.SetTextAreaBottomInset(0.10))
    editor.set(TextDisplayIntent.SetTypewriterScrolling(typewriter))
    editor

  private val documents =
    List(
      ("code", code, Some(LanguageId.Scala)),
      ("prose", prose, None),
      ("Markdown", markdown, Some(LanguageId.Markdown))
    )

  for
    (name, text, language) <- documents
    margins                <- List(false, true)
    typewriter             <- List(false, true)
  do
    val setUp =
      s"${if margins then "with" else "without"} margins and typewriter scrolling ${if typewriter then "on" else "off"}"
    s"A click in $name $setUp" should "put the caret at the character under the pointer, wherever the view is" in {
      val shown = editor(text, language, margins, typewriter)
      for
        move  <- List(None, Some(ScrollDown(9)), Some(MoveToEndOfFile))
        share <- List(0.1, 0.5, 0.9)
      do
        move.foreach(shown.send)
        val at       = shown.point(share)
        val expected = shown.characterUnder(at)
        shown.click(at)
        withClue(s"$move, $share down the pane: ")(shown.caret shouldBe expected)
    }

  for (name, text, language) <- documents do
    s"A double click in $name with typewriter scrolling on" should "select the word the first click landed on, though that click moved the text" in {
      val shown   = editor(text, language, margins = false, typewriter = true)
      val at      = shown.point(0.9)
      val clicked = shown.characterUnder(at)
      val before  = shown.view

      shown.click(at)
      shown.view should not be before
      shown.press(at, count = 2)
      shown.selection shouldBe Some(shown.wordAt(clicked))
      shown.click(at, count = 2)
      shown.selection shouldBe Some(shown.wordAt(clicked))
    }

  for (name, text, language) <- documents do
    s"A click in $name before the frame showing the last one" should "land on the text that is on screen" in {
      val shown = editor(text, language, margins = false, typewriter = true)
      shown.showFrame()
      val next   = shown.point(0.2)
      val aimed  = shown.characterUnder(next)
      val before = shown.view

      shown.click(shown.point(0.9))
      shown.view should not be before
      shown.click(next)
      shown.caret shouldBe aimed
    }

    it should "land on the moved text once that frame is on screen" in {
      val shown = editor(text, language, margins = false, typewriter = true)
      shown.showFrame()
      shown.click(shown.point(0.9))
      shown.showFrame()
      val next  = shown.point(0.2)
      val aimed = shown.characterUnder(next)
      shown.click(next)
      shown.caret shouldBe aimed
    }

    it should "land where it was pressed when that frame comes before the release" in {
      val shown = editor(text, language, margins = false, typewriter = true)
      shown.showFrame()
      val next  = shown.point(0.2)
      val aimed = shown.characterUnder(next)
      shown.click(shown.point(0.9))
      shown.press(next, count = 1)
      shown.showFrame()
      shown.release(next)
      shown.caret shouldBe aimed
    }

    it should "select the word pressed when that frame comes between the clicks of a double click" in {
      val shown = editor(text, language, margins = false, typewriter = true)
      shown.showFrame()
      val at      = shown.point(0.9)
      val clicked = shown.characterUnder(at)
      shown.click(at)
      shown.showFrame()
      shown.click(at, count = 2)
      shown.selection shouldBe Some(shown.wordAt(clicked))
    }

  for typewriter <- List(false, true) do
    val scrolling = s"with typewriter scrolling ${if typewriter then "on" else "off"}"

    s"The second press of a double click $scrolling" should "select the word, and a wobble before the release keep it" in {
      val shown   = editor(prose, None, margins = false, typewriter)
      val at      = shown.point(0.9)
      val clicked = shown.characterUnder(at)
      shown.click(at)
      shown.press(at, count = 2)
      val word = shown.wordAt(clicked)
      shown.selection shouldBe Some(word)
      shown.drag(shown.pointOf(clicked.copy(column = clicked.column + 1)))
      shown.selection shouldBe Some(word)
    }

    s"The third press of a triple click $scrolling" should "select the line, and a wobble before the release keep it" in {
      val shown   = editor(code, Some(LanguageId.Scala), margins = false, typewriter)
      val at      = shown.point(0.9)
      val clicked = shown.characterUnder(at)
      (1 to 2).foreach(shown.click(at, _))
      shown.press(at, count = 3)
      val line = shown.lineAt(clicked)
      shown.selection shouldBe Some(line)
      shown.drag(shown.pointOf(clicked.copy(column = clicked.column + 1)))
      shown.selection shouldBe Some(line)
    }

  "A drag that began on a double click" should "take in whole words either side, keeping the word it began on" in {
    val shown = editor("alpha beta gamma delta", None, margins = false, typewriter = false)
    val beta  = shown.pointOf(CursorPosition(0, 7))
    shown.click(beta)
    shown.press(beta, count = 2)
    shown.drag(shown.pointOf(CursorPosition(0, 13)))
    shown.selection shouldBe Some(Selection(CursorPosition(0, 6), CursorPosition(0, 16)))
    shown.drag(shown.pointOf(CursorPosition(0, 2)))
    shown.selection shouldBe Some(Selection(CursorPosition(0, 10), CursorPosition(0, 0)))
  }

  "A drag that began on a triple click" should "take in whole lines either side, keeping the line it began on" in {
    val shown  = editor("first one\nsecond one\nthird one", None, margins = false, typewriter = false)
    val second = shown.pointOf(CursorPosition(1, 3))
    (1 to 2).foreach(shown.click(second, _))
    shown.press(second, count = 3)
    shown.drag(shown.pointOf(CursorPosition(2, 4)))
    shown.selection shouldBe Some(Selection(CursorPosition(1, 0), CursorPosition(2, 9)))
    shown.drag(shown.pointOf(CursorPosition(0, 4)))
    shown.selection shouldBe Some(Selection(CursorPosition(1, 10), CursorPosition(0, 0)))
  }

  "A press that became a drag" should "not decide where a later click lands" in {
    val shown = editor(code, Some(LanguageId.Scala), margins = false, typewriter = false)
    val at    = shown.point(0.5)
    shown.press(at, count = 1)
    shown.drag(shown.point(0.2))
    shown.send(ScrollDown(9))
    val expected = shown.characterUnder(at)
    shown.release(at)
    shown.caret shouldBe expected
  }

  "A click aimed at text deleted since the frame on screen" should "land where the document now ends" in {
    val shown = editor("first line\nlast words", None, margins = false, typewriter = false)
    shown.showFrame()
    List(SelectAll, DeleteBackward, InsertChar('w')).foreach(shown.send)
    shown.click(shown.point(0.9))
    shown.caret shouldBe CursorPosition(0, 1)
  }

  "A triple click with typewriter scrolling on" should "select the line the first click landed on" in {
    val shown   = editor(code, Some(LanguageId.Scala), margins = false, typewriter = true)
    val at      = shown.point(0.9)
    val clicked = shown.characterUnder(at)
    (1 to 3).foreach(shown.click(at, _))
    shown.selection.map(selection => (selection.anchor.line, selection.focus.line)) shouldBe
      Some((clicked.line, clicked.line))
  }

  "A double click after the text it began on is gone" should "select the word under the pointer" in {
    val shown = editor("first line\nlast words", None, margins = false, typewriter = false)
    val at    = shown.point(0.9)
    shown.click(at)
    List(SelectAll, DeleteBackward, InsertChar('w')).foreach(shown.send)
    shown.click(at, count = 2)
    shown.selection shouldBe Some(shown.wordAt(CursorPosition(0, 1)))
  }
