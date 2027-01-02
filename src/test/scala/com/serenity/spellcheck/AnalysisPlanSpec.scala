package com.serenity.spellcheck

import com.serenity.config.AppConfig
import com.serenity.rope.Rope
import com.serenity.spellcheck.IncrementalSpellFixture.{*, given}
import com.serenity.state.models.{AppState, Buffer, Document, SpellCheckCacheEntry}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A plan leaves the documents with nothing to continue from to be read a slice at a time, and its entries, once those
  * are read, are the ones [[SpellChecker.analyzedEntries]] gives.
  */
class AnalysisPlanSpec extends AnyFlatSpec with Matchers:

  private val text = Rope((0 until 40).map(line => if line % 10 == 0 then "teh cat" else "the cat").mkString("\n"))

  /** A document opened and never checked: nothing to continue from. */
  private def opened(content: Rope): AppState =
    val base = AppState.initial
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> Buffer(bufferId, Document(content))),
        bufferOrder = List(bufferId),
        config = AppConfig.default.withSpellCheck(config)
      )
    )

  private def finishedEntries(plan: AnalysisPlan): Map[com.serenity.lsp.client.DocumentUri, SpellCheckCacheEntry] =
    plan.ready ++ plan.pending.map { (uri, pending) =>
      val analysis = Iterator
        .iterate(pending.pass.step(() => true))(_.left.flatMap(_.step(() => true)))
        .collectFirst { case Right(done) => done }
        .getOrElse(fail("the pass never finished"))
      uri -> pending.entry(analysis)
    }

  private def diagnostics(entries: Map[com.serenity.lsp.client.DocumentUri, SpellCheckCacheEntry]) =
    entries.view.mapValues(entry => (entry.fingerprint, entry.diagnostics, entry.contentVersion)).toMap

  "A plan" should "leave a document never checked as a pass, whose entry is the one a check in one go gives" in {
    val state = opened(text)
    val plan  = AnalysisPlan.of(state, snapshot, Map.empty)
    plan.pending.keySet shouldBe Set(SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId)))
    plan.pending.values.map(_.pass.nextLine) shouldBe List(0)
    diagnostics(finishedEntries(plan)) shouldBe diagnostics(SpellChecker.analyzedEntries(state, snapshot))
  }

  it should "give a checked document edited since as an entry ready now, continued from the last check" in {
    val checked = refreshed(stateWith(text))
    val state   = edited(checked, text.insert(3, "x").getOrElse(text))
    val plan    = AnalysisPlan.of(state, snapshot, Map.empty)
    plan.pending shouldBe empty
    diagnostics(plan.ready) shouldBe diagnostics(SpellChecker.analyzedEntries(state, snapshot))
  }

  it should "carry on a pass left partway when the text is edited past the line it reads next" in {
    val state   = opened(text)
    val uri     = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))
    val partway = WholePass.start(text, dictionary).step(() => false).left.flatMap(_.step(() => false))
    val pass    = partway.left.getOrElse(fail("a two-line read finished a forty-line text"))
    val later   = text.insert(text.lineColumnToOffset(30, 0), "teh ").getOrElse(text)
    val plan    = AnalysisPlan.of(edited(state, later), snapshot, Map(uri -> pass))
    plan.pending.get(uri).map(_.pass.nextLine) shouldBe Some(2)
    diagnostics(finishedEntries(plan)) shouldBe diagnostics(
      SpellChecker.analyzedEntries(edited(state, later), snapshot)
    )
  }

  it should "start a pass left partway again when the text is edited before the line it reads next" in {
    val state   = opened(text)
    val uri     = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))
    val partway = WholePass.start(text, dictionary).step(() => false).left.flatMap(_.step(() => false))
    val pass    = partway.left.getOrElse(fail("a two-line read finished a forty-line text"))
    val earlier = text.insert(0, "teh ").getOrElse(text)
    AnalysisPlan.of(edited(state, earlier), snapshot, Map(uri -> pass)).pending.get(uri).map(_.pass.nextLine) shouldBe
      Some(0)
  }

  it should "start again a pass read against another dictionary" in {
    val state   = opened(text)
    val uri     = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))
    val other   = dictionary.copy(words = dictionary.words + "teh")
    val partway = WholePass.start(text, other).step(() => false)
    val pass    = partway.left.getOrElse(fail("a one-line read finished a forty-line text"))
    AnalysisPlan.of(state, snapshot, Map(uri -> pass)).pending.get(uri).map(_.pass.nextLine) shouldBe Some(0)
  }
