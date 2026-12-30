package com.serenity.state.manager

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.text.WordStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A double-click in prose selects the bare word (#3225); in code it keeps selecting to the next space. */
class ProseWordDoubleClickSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def selected(text: String, column: Int, words: WordStyle, hidden: Set[Int] = Set.empty): Option[String] =
    val buffer = Buffer.fromString(BufferId(0), text)
    EditorMouseTargeting
      .wordSelectionAtCursor(buffer, CursorPosition(0, column), words, hidden)
      .map(selection => text.substring(selection.anchor.column, selection.focus.column))

  "A double-click in prose" should "select the word without the punctuation around it" in {
    selected("He said, “Hello.” Then", 5, WordStyle.Prose) shouldBe Some("said")
    selected("He said, “Hello.” Then", 12, WordStyle.Prose) shouldBe Some("Hello")
  }

  it should "select the whole word from any part of it, apostrophes and all" in {
    selected("I don't know", 6, WordStyle.Prose) shouldBe Some("don't")
    selected("rock'n'roll", 7, WordStyle.Prose) shouldBe Some("rock'n'roll")
  }

  it should "find the same word among the characters the view shows" in {
    selected("a **bold** word", 6, WordStyle.Prose, hidden = Set(2, 3, 8, 9)) shouldBe Some("bold")
  }

  "A double-click in code" should "keep selecting from the word stop to the next space" in {
    selected("I don't know", 6, WordStyle.Code) shouldBe Some("t")
  }
