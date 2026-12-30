package com.serenity.spellcheck

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.config.AppConfig
import com.serenity.rope.{Balance, Rope}
import com.serenity.testkit.VariedVocabulary
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A spell pass remembers which tokens the dictionary accepted, since prose repeats its words and the answer depends
  * only on the token and the dictionary (#3225 item 6). Measured on a varied vocabulary, it halves the time a whole
  * pass spends judging words; on the novel fixture, which repeats a few hundred words, it would look far better.
  */
class RememberedAcceptanceSpec extends AnyFlatSpec with Matchers:

  private given Balance = Balance.default

  private lazy val dictionary =
    DictionaryLoader.loadSnapshot(AppConfig.default.languageToolsConfig.spellCheck, DictionaryCache()).context

  private lazy val varied = VariedVocabulary.prose(dictionary, paragraphs = 300, seed = 7L)

  "Remembered acceptance" should "ask the dictionary once for each distinct token" in {
    val asked = AtomicInteger(0)
    val accepted = SpellChecker.remembering(token =>
      asked.incrementAndGet(); token.length > 3
    )
    val tokens = List("harbour", "the", "harbour", "boats", "the", "harbour")
    tokens.map(accepted) shouldBe List(true, false, true, true, false, true)
    asked.get shouldBe 3
  }

  it should "find exactly what judging every token afresh finds, over a varied vocabulary" in {
    val lines      = ProseTokenizer.lines(varied)
    val remembered = SpellChecker.remembering(SpellChecker.accepts(_, dictionary))
    lines.map(SpellChecker.lineDiagnostics(_, dictionary, remembered)) shouldBe
      lines.map(SpellChecker.lineDiagnostics(_, dictionary))
    lines.flatMap(SpellChecker.lineDiagnostics(_, dictionary)) should not be empty
  }

  "A whole spell pass" should "find what it found before acceptance was remembered" in {
    val text = Rope(varied)
    ParagraphSpellCheck.analyze(text, None, dictionary).unknownWords shouldBe
      ProseTokenizer.lines(varied).flatMap(SpellChecker.lineDiagnostics(_, dictionary))
  }
