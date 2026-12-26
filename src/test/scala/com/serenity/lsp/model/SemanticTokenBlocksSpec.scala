package com.serenity.lsp.model

import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** [[SemanticTokenData]] keeps its tokens in blocks of lines so an edit costs the blocks it touches, not every token.
  * Whatever the blocks, it holds exactly the tokens the one flat array held through the same edits and range answers.
  */
class SemanticTokenBlocksSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 300)

  private val types     = List("keyword", "string", "variable")
  private val modifiers = List("declaration", "readonly")

  private val tokenGen: Gen[SemanticToken] =
    for
      line      <- Gen.choose(0, 300)
      start     <- Gen.choose(0, 60)
      length    <- Gen.choose(1, 6)
      tokenType <- Gen.oneOf(types)
      modifier  <- Gen.someOf(modifiers)
    yield SemanticToken(line, start, length, tokenType, modifier.toSet)

  private val tokensGen: Gen[List[SemanticToken]] =
    Gen
      .listOf(tokenGen)
      .map(
        _.distinctBy(token => (token.line, token.startCharacter)).sortBy(token => (token.line, token.startCharacter))
      )

  private val positionGen: Gen[LspPosition] = Gen.zip(Gen.choose(0, 310), Gen.choose(0, 70)).map(LspPosition.apply)

  private val changeGen: Gen[TextChangeDiff.Change] =
    for
      from <- positionGen
      to   <- positionGen
      text <- Gen.oneOf("", "x", "abc", "\n", "a\nbc", "\n\n", "\n\n\n\n")
    yield
      val inOrder      = from.line < to.line || (from.line == to.line && from.character <= to.character)
      val (start, end) = if inOrder then (from, to) else (to, from)
      TextChangeDiff.Change(LspRange(start, end), 0, text)

  private enum Step:
    case Edit(change: TextChangeDiff.Change)
    case Range(first: Int, last: Int, tokens: List[SemanticToken])

  private val stepGen: Gen[Step] =
    Gen.frequency(
      4 -> changeGen.map(Step.Edit(_)),
      1 -> (for
        first  <- Gen.choose(0, 310)
        span   <- Gen.choose(0, 80)
        tokens <- tokensGen
      yield Step.Range(first, first + span, tokens))
    )

  private def lines(held: SemanticTokenData): Range = 0 to held.tokens.lastOption.fold(0)(_.line + 2)

  "SemanticTokenData" should "hold the flat array's tokens, line by line, through any edits and range answers" in
    forAll(tokensGen, Gen.listOf(stepGen)) { (tokens, steps) =>
      val (blocks, flat) = steps.foldLeft((SemanticTokenData.from(tokens), FlatSemanticTokens.from(tokens))) {
        case ((blocks, flat), Step.Edit(change)) => (blocks.acceptEdit(change), flat.acceptEdit(change))
        case ((blocks, flat), Step.Range(first, last, replacement)) =>
          (
            blocks.replaceLines(first, last, SemanticTokenData.from(replacement)),
            flat.replaceLines(first, last, FlatSemanticTokens.from(replacement))
          )
      }
      blocks.tokens shouldBe flat.tokens
      blocks.size shouldBe flat.size
      lines(blocks).foreach(line => withClue(s"line $line: ")(blocks.onLine(line) shouldBe flat.onLine(line)))
    }

  it should "decode a wire result to the flat array's tokens" in
    forAll(Gen.listOf(Gen.choose(0, 9)).map(_.take(60)), Gen.choose(0, 4)) { (deltas, seed) =>
      val data =
        IArray.from(deltas.grouped(5).filter(_.length == 5).flatMap(group => group.updated(3, (group(3) + seed) % 4)))
      val legend = SemanticTokensLegend(types, modifiers)
      SemanticTokenData.decode(data, legend).tokens shouldBe FlatSemanticTokens.decode(data, legend).tokens
    }

  // An Enter can grow the block it lands in past BlockLines, which is cut in two again.
  it should "rebuild only the block an edit touches, at most cut in two, moving the rest as they are" in {
    val tokens = List.tabulate(100_000)(index => SemanticToken(index / 5, index % 5 * 4, 3, "variable", Set.empty))
    val held   = SemanticTokenData.from(tokens)
    val enter  = TextChangeDiff.Change(LspRange(LspPosition(10_000, 2), LspPosition(10_000, 2)), 0, "\n")
    val typed  = TextChangeDiff.Change(LspRange(LspPosition(10_000, 2), LspPosition(10_000, 2)), 0, "x")

    held.acceptEdit(enter).blocksRebuiltFrom(held) should be <= 2
    held.acceptEdit(typed).blocksRebuiltFrom(held) shouldBe 1
    held.acceptEdit(enter).tokens.lastOption shouldBe Some(SemanticToken(20_000, 16, 3, "variable", Set.empty))
  }
