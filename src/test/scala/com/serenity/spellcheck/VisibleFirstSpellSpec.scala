package com.serenity.spellcheck

import com.serenity.config.AppConfig
import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.Rope
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A document just opened has the lines on screen checked and published before the whole of it, so the squiggles a
  * writer can see do not wait for the rest (#3225). The preview shows what the whole check shows on those lines, and
  * the whole check, published after it, leaves what it would have left without one.
  */
class VisibleFirstSpellSpec extends AnyFlatSpec with Matchers:

  import IncrementalSpellFixture.{given, *}

  private val text: Rope =
    Rope(
      (0 until 100)
        .map { line =>
          if line == 25 || line == 35 then "```"
          else if line % 7 == 0 then "teh cat sat"
          else "the cat sat"
        }
        .mkString("\n")
    )

  /** The document just opened, unchecked, scrolled to `top` with `visible` lines on screen and its caret on `caret`. */
  private def opened(top: Int, visible: Int, caret: Int): AppState =
    val base = AppState.initial
    val buffer = Buffer(
      bufferId,
      Document(text),
      editing = EditingState(List(CursorPosition(caret, 0))),
      viewport = Viewport(topLine = top, visibleLines = visible, visibleColumns = 80)
    )
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        config = AppConfig.default.withSpellCheck(config)
      )
    )

  private def checkedWhole(state: AppState): AppState =
    SpellChecker.applyIfCurrent(
      state,
      SpellChecker.analyzedEntries(state, snapshot),
      SpellChecker.analysisFingerprints(state, snapshot.fingerprints),
      snapshot.fingerprints
    )

  private def uriOf(state: AppState): DocumentUri = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))

  private def marksOn(state: AppState, lines: Range): List[Diagnostic] =
    state.runtime.languageService.diagnosticsState.diagnostics
      .get(uriOf(state))
      .fold(List.empty[Diagnostic])(_.all)
      .filter(mark => lines.contains(mark.range.start.line))
      .sortBy(mark => (mark.range.start.line, mark.range.start.character))

  private def windows(state: AppState): List[Range] =
    SpellPreview.of(state, dictionary).map(preview => preview.first to preview.last)

  private def previewed(state: AppState): AppState =
    SpellPreview.published(state, SpellPreview.of(state, dictionary))

  "A preview of the lines on screen" should "show what the whole check shows on them, and nothing elsewhere" in {
    val state = opened(top = 40, visible = 10, caret = 45)
    windows(state) shouldBe List(30 to 60)
    marksOn(previewed(state), 30 to 60) should not be empty
    marksOn(previewed(state), 30 to 60) shouldBe marksOn(checkedWhole(state), 30 to 60)
    marksOn(previewed(state), 0 to 29) shouldBe empty
    marksOn(previewed(state), 61 to 99) shouldBe empty
  }

  it should "read its first line in the region that line opens in, inside a fence" in {
    val state = opened(top = 31, visible = 3, caret = 31)
    windows(state) shouldBe List(28 to 37)
    marksOn(previewed(state), 28 to 37) shouldBe marksOn(checkedWhole(state), 28 to 37)
  }

  it should "cover the caret's line when the caret is off screen" in {
    val state = opened(top = 0, visible = 10, caret = 91)
    windows(state) shouldBe List(0 to 20, 81 to 99)
    windows(state).foreach(window => marksOn(previewed(state), window) shouldBe marksOn(checkedWhole(state), window))
  }

  "A preview of a document edited since" should "not be published" in {
    val state  = opened(top = 40, visible = 10, caret = 45)
    val stale  = SpellPreview.of(state, dictionary)
    val edited = IncrementalSpellFixture.edited(state, Rope(text.collect() + "\n"))
    SpellPreview.published(edited, stale) shouldBe edited
  }

  "A document typed into before its first whole check" should "still be previewed, on the text it has now" in {
    val state = opened(top = 40, visible = 10, caret = 45)
    val lines = text.collect().split("\n", -1).toVector
    val typed = IncrementalSpellFixture.edited(state, Rope(lines.updated(45, "the cta sat").mkString("\n")))
    val dirty = typed.copy(persisted =
      typed.persisted.copy(buffers =
        typed.persisted.buffers.updatedWith(bufferId)(
          _.map(buffer => buffer.copy(document = buffer.document.copy(isDirty = true)))
        )
      )
    )
    windows(dirty) shouldBe List(30 to 60)
    marksOn(previewed(dirty), 45 to 45) should not be empty
    marksOn(previewed(dirty), 30 to 60) shouldBe marksOn(checkedWhole(dirty), 30 to 60)
  }

  "A document already checked" should "be neither previewed nor have a stale preview published over its marks" in {
    val state   = opened(top = 40, visible = 10, caret = 45)
    val stale   = SpellPreview.of(state, dictionary)
    val checked = checkedWhole(state)
    SpellPreview.of(checked, dictionary) shouldBe empty
    SpellPreview.published(checked, stale) shouldBe checked
  }

  "The whole check published after its preview" should "leave what it leaves without one" in {
    val state = opened(top = 40, visible = 10, caret = 45)
    marksOn(checkedWhole(previewed(state)), 0 to 99) shouldBe marksOn(checkedWhole(state), 0 to 99)
  }

  "A preview" should "keep the marks other sources put on its lines" in {
    val state = opened(top = 40, visible = 10, caret = 45)
    val lsp = Diagnostic(
      range = LspRange(LspPosition(42, 0), LspPosition(42, 3)),
      severity = Some(DiagnosticSeverity.Error),
      message = "type mismatch",
      source = Some("lsp")
    )
    val held = state.runtime.languageService.diagnosticsState
    val withLsp = state.copy(runtime =
      state.runtime.copy(languageService =
        state.runtime.languageService.copy(diagnosticsState = held.published(uriOf(state), List(lsp)))
      )
    )
    marksOn(previewed(withLsp), 42 to 42) should contain(lsp)
    marksOn(previewed(withLsp), 42 to 42) should have size 2
  }

  it should "leave a document with a missing dictionary to the whole check's notice" in {
    val state   = opened(top = 40, visible = 10, caret = 45)
    val missing = dictionary.copy(failures = List("en"))
    SpellPreview.of(state, missing) shouldBe empty
  }
