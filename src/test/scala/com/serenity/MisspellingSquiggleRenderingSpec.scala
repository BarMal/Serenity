package com.serenity

import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.Balance
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1809: a misspelling read as a yellow warning highlight. It is drawn as a squiggle under the word in the theme's
  * error colour instead, leaving the word's own background untouched.
  */
class MisspellingSquiggleRenderingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  /** Laid out on the cell grid in a window: it has no ligatures, and at this size its letters are 8 whole pixels wide.
    */
  private val codeFont = FontSpec(
    "Monaspace Neon",
    "Monaspace Neon Regular",
    12.9032f,
    bold = false,
    italic = false,
    ligatures = false,
    strikethrough = false
  )

  private def misspelling(severity: DiagnosticSeverity) = Diagnostic(
    range = LspRange(LspPosition(0, 6), LspPosition(0, 10)),
    severity = Some(severity),
    message = "Possible spelling issue: beta",
    source = Some(SpellChecker.Source),
    code = Some("unknown-word")
  )

  private def render(
    theme: Theme,
    diagnostic: Diagnostic,
    language: Option[LanguageId] = None,
    measuresText: Boolean = true
  ): MockRenderSurface =
    val plain = Buffer.fromString(bufferId, "alpha beta gamma")
    val buffer = plain.copy(
      document = plain.document.copy(language = language),
      editing = EditingState(List(CursorPosition(0, 0)))
    )
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = theme,
        config = com.serenity.config.AppConfig.default.withSyntaxHighlighting(false)
      ),
      runtime = AppState.initial.runtime.copy(
        languageService = LanguageServiceState(
          diagnosticsState = DiagnosticsState(diagnostics =
            Map(SpellChecker.diagnosticsUri(buffer) -> LineDiagnostics.of(List(diagnostic)))
          )
        )
      )
    )
    val surface = new MockRenderSurface(100, 30, measuresText = measuresText)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      ViewportSize(100, 30),
      codeFont,
      TestFontSpecs.logical("Serif", 12f),
      TestMeasure.cellMetrics(codeFont),
      cursorColor = None,
      TestMeasure.renderCaches()
    )
    surface

  private def wordRun(surface: MockRenderSurface, word: String): MockRenderSurface#DrawRunPxCall =
    surface.drawRunPxCalls.filter(_.s.contains(word)).lastOption.getOrElse(fail(s"Expected \"$word\" to be drawn"))

  "A misspelled word" should "keep the background of the words around it" in
    List(Theme.light, Theme.dark).foreach { theme =>
      val surface = render(theme, misspelling(DiagnosticSeverity.Warning))

      wordRun(surface, "beta").background shouldBe wordRun(surface, "alpha").background
    }

  it should "be underlined by a squiggle in the theme's error colour spanning the word" in
    List(Theme.light, Theme.dark).foreach { theme =>
      val surface  = render(theme, misspelling(DiagnosticSeverity.Warning))
      val line     = wordRun(surface, "alpha")
      val squiggle = surface.fillPixelRectCalls.filter(_.color == theme.error.foreground)

      squiggle should not be empty
      squiggle.map(_.yPx).distinct.size should be > 1
      squiggle.map(_.yPx).min should be >= line.yPx + line.ascentPx
      squiggle.map(_.xPx).max - squiggle.map(_.xPx).min should be > 0
    }

  it should "be drawn the same way whatever severity the diagnostic carries" in {
    val surface = render(Theme.light, misspelling(DiagnosticSeverity.Information))

    surface.fillPixelRectCalls.filter(_.color == Theme.light.error.foreground) should not be empty
  }

  private def squiggle(surface: MockRenderSurface, theme: Theme) =
    surface.fillPixelRectCalls.filter(_.color == theme.error.foreground)

  /** The row `word` was drawn on cell by cell, and the cells it takes there. */
  private def cellsOf(surface: MockRenderSurface, word: String): (Int, Range) =
    (0 until surface.height)
      .map(row => row -> (0 until surface.width).map(surface.getChar(_, row)).mkString.indexOf(word))
      .collectFirst { case (row, start) if start >= 0 => row -> (start until start + word.length) }
      .getOrElse(fail(s"\"$word\" was not drawn on the cell grid"))

  "A misspelled word in a code file" should "be marked by a squiggle under its cells, in its own colours" in
    List(Theme.light, Theme.dark).foreach { theme =>
      val surface = render(theme, misspelling(DiagnosticSeverity.Warning), Some(LanguageId.Scala))
      surface.drawRunPxCalls.filter(_.s.contains("beta")) shouldBe empty
      val (row, word) = cellsOf(surface, "beta")
      val mark        = squiggle(surface, theme)
      val cell        = TestMeasure.cellMetrics(codeFont)

      mark.map(_.xPx).min shouldBe cell.toPixelX(word.start)
      mark.map(rect => rect.xPx + rect.widthPx).max shouldBe cell.toPixelX(word.end)
      mark.map(_.yPx).distinct.size should be > 1
      mark.map(_.yPx).max should be < (row + 1) * cell.lineHeight
      word.foreach(x => surface.getFg(x, row) shouldBe surface.getFg(cellsOf(surface, "alpha")._2.start, row))
    }

  it should "keep the terminal's underline, which has no pixels to draw a squiggle with" in {
    val surface =
      render(Theme.light, misspelling(DiagnosticSeverity.Warning), Some(LanguageId.Scala), measuresText = false)

    squiggle(surface, Theme.light) shouldBe empty
    val (row, word) = cellsOf(surface, "beta")
    word.foreach(x => surface.getFg(x, row) shouldBe Theme.light.error.foreground)
  }
