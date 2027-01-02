package com.serenity.spellcheck

import com.serenity.rope.Rope
import com.serenity.spellcheck.IncrementalSpellFixture.{dictionary, given}
import com.serenity.state.models.SpellCheckAnalysis
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** A whole-document check taken a slice at a time must find exactly what the check taken in one go finds. */
class WholePassSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  // Fences and front matter among the words, so a slice can end inside a region that changes how later lines read.
  private val tokens: Gen[String] = Gen.oneOf(
    "the ",
    "cat ",
    "teh ",
    "wurld ",
    "Hello ",
    "don't ",
    ". ",
    "\n",
    "\n\n",
    "```\n",
    "~~~\n",
    "---\n",
    "...\n",
    "`code` ",
    "https://x.y/z "
  )

  private val genDocument: Gen[String] = Gen.listOf(tokens).map(_.mkString)

  /** Steps `pass` to its end, `lines` lines a slice. */
  private def finished(pass: WholePass, lines: Int): SpellCheckAnalysis =
    def slice(): () => Boolean =
      val left = Iterator.continually(()).take(lines - 1)
      () => left.hasNext && { left.next(); true }
    Iterator
      .iterate[Either[WholePass, SpellCheckAnalysis]](Left(pass))(_.left.flatMap(_.step(slice())))
      .collectFirst { case Right(analysis) => analysis }
      .getOrElse(fail("the pass never finished"))

  private def inOneGo(content: Rope): SpellCheckAnalysis = ParagraphSpellCheck.analyze(content, None, dictionary)

  private def same(sliced: SpellCheckAnalysis, whole: SpellCheckAnalysis): Unit =
    sliced.content.collect() shouldBe whole.content.collect()
    sliced.regionChanges shouldBe whole.regionChanges
    sliced.unknownWords shouldBe whole.unknownWords
    sliced.reread shouldBe whole.reread

  "A whole pass" should "find what the check in one go finds, whatever the slices" in
    forAll(genDocument, Gen.choose(1, 6), minSuccessful(300)) { (text, lines) =>
      val content = Rope(text)
      same(finished(WholePass.start(content, dictionary), lines), inOneGo(content))
    }

  it should "read at least one line each step, however soon its slice ends" in {
    val pass = WholePass.start(Rope("the cat\nteh\nwurld\n"), dictionary)
    pass.step(() => false).left.map(_.nextLine) shouldBe Left(1)
  }

  it should "resume on a text edited at or past the line it reads next, and find what a check of that text finds" in
    forAll(genDocument, Gen.choose(1, 4), tokens, Gen.choose(0, 1000), minSuccessful(300)) {
      (text, steps, inserted, offset) =>
        val content = Rope(text)
        val partway = Iterator
          .iterate[Either[WholePass, SpellCheckAnalysis]](Left(WholePass.start(content, dictionary)))(
            _.left.flatMap(_.step(() => false))
          )
          .take(steps + 1)
          .toList
          .last
        partway.left.foreach { pass =>
          val resumeAt = content.lineColumnToOffset(pass.nextLine, 0)
          val at       = resumeAt + offset % (content.weight - resumeAt + 1)
          val edited   = content.insert(at, inserted).getOrElse(content)
          val resumed  = pass.resumedOn(edited).getOrElse(fail(s"an edit at $at, past $resumeAt, restarted the pass"))
          same(finished(resumed, 2), inOneGo(edited))
        }
    }

  it should "start again when the text is edited before the line it reads next" in {
    val content = Rope("the cat\nteh\nwurld\nhello\n")
    val partway = WholePass.start(content, dictionary).step(() => false).left.flatMap(_.step(() => false))
    partway.left.map(pass => pass.resumedOn(content.insert(0, "the ").getOrElse(content))) shouldBe Left(None)
  }
