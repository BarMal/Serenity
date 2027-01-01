package com.serenity

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, LineNumberDivider, LineNumberSide}
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import com.serenity.testkit.ActivePane
import com.serenity.ui.layout.{LayoutEngine, LayoutRect}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The three dividers `editor.line_number_divider` offers, as pixels from the real renderer. The column they share is
  * there for each of them, so whatever differs between two of them has to lie inside it.
  */
class LineNumberDividerRenderSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val scales = List(1.0, 2.0)

  /** Where a logical pixel is not a whole number of device pixels, and rows are redrawn rather than moved. */
  private val fractionalScales = List(1.25, 1.5)

  private def stateWith(
    divider: LineNumberDivider,
    side: LineNumberSide = LineNumberSide.Left,
    language: Option[LanguageId] = Some(LanguageId.Scala)
  ): AppState =
    val config = AppConfig.conventional.withLineNumbers(true).withLineNumberDivider(divider)
    stateOf(
      codeLines.mkString("\n"),
      CursorPosition(10, 0),
      language = language,
      chrome = config.withLineNumberLayout(config.lineNumberLayout.copy(side = side))
    )

  private def withErrorOnEveryLine(state: AppState): AppState =
    val diagnostics = codeLines.indices.toList.map(line =>
      Diagnostic(LspRange(LspPosition(line, 0), LspPosition(line, 4)), Some(DiagnosticSeverity.Error), "problem")
    )
    val uri = SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))
    state.copy(runtime =
      state.runtime.copy(languageService =
        LanguageServiceState(diagnosticsState = DiagnosticsState(Map(uri -> LineDiagnostics.of(diagnostics))))
      )
    )

  /** Each counter with the pixel columns of its divider's cell, nearest the text last. */
  private def dividerColumns(state: AppState, scale: Double): List[(LayoutRect, List[Int])] =
    val pane = ActivePane.of(state, LayoutEngine.calculateLayout(state, viewport))
    def columns(cellX: Int): List[Int] =
      val left  = math.round(cellMetrics.toPixelX(cellX) * scale).toInt
      val right = math.round(cellMetrics.toPixelX(cellX + 1) * scale).toInt
      (left until right).toList
    pane.lineNumberRect.map(rect => rect -> columns(rect.right - 1)).toList ++
      pane.rightLineNumberRect.map(rect => rect -> columns(rect.x).reverse)

  private def rows(rect: LayoutRect, scale: Double): Range =
    math.round(cellMetrics.toPixelY(rect.y) * scale).toInt until math
      .round(cellMetrics.toPixelY(rect.bottom) * scale)
      .toInt

  private def rgb(frame: FramePixels, x: Int, y: Int): Int = frame.rgbAt(x, y) & 0xffffff

  for
    scale <- scales
    side  <- LineNumberSide.values
  do
    val where = s"with line numbers ${side.configKey} at ${scale}x"

    s"No divider $where" should "leave its column in the line numbers' own background" in {
      val state = stateWith(LineNumberDivider.Absent, side)
      val frame = cold(state, scale)
      val panel = state.persisted.theme.panel.background.argb & 0xffffff

      dividerColumns(state, scale) should not be empty
      dividerColumns(state, scale).foreach { (rect, columns) =>
        (for x <- columns; y <- rows(rect, scale) if rgb(frame, x, y) != panel yield (x, y)) shouldBe empty
      }
    }

    s"A hairline $where" should "be one logical pixel in the border colour, against the text" in {
      val state   = stateWith(LineNumberDivider.Hairline, side)
      val frame   = cold(state, scale)
      val border  = state.persisted.theme.panelBorder.argb & 0xffffff
      val without = cold(stateWith(LineNumberDivider.Absent, side), scale)

      val expected = dividerColumns(state, scale).flatMap((rect, columns) =>
        for x <- columns.takeRight(scale.toInt); y <- rows(rect, scale) yield (x, y)
      )
      expected.filterNot((x, y) => rgb(frame, x, y) == border) shouldBe empty
      (for
        y <- 0 until frame.heightPx
        x <- 0 until frame.widthPx
        if rgb(frame, x, y) != rgb(without, x, y)
      yield (x, y)).toSet shouldBe expected.toSet
    }

    s"A stripe $where" should "fill its whole column with the border colour" in {
      val state  = stateWith(LineNumberDivider.Stripe, side)
      val frame  = cold(state, scale)
      val border = state.persisted.theme.panelBorder.argb & 0xffffff

      dividerColumns(state, scale).foreach { (rect, columns) =>
        (for x <- columns; y <- rows(rect, scale) if rgb(frame, x, y) != border yield (x, y)) shouldBe empty
      }
    }

  for
    divider <- LineNumberDivider.values
    scale   <- scales ++ fractionalScales
    measure <- List("on the cell grid" -> Some(LanguageId.Scala), "measured" -> None)
  do
    val (how, language) = measure

    s"Typing beside line numbers $how with divider ${divider.configKey} at ${scale}x" should
      "leave the frame a cold draw makes, markers included" in {
        val start   = withErrorOnEveryLine(stateWith(divider, LineNumberSide.Both, language))
        val session = Session(scale)
        val _       = session.settle(start)

        val (last, image) = List(3, 20, 21, 8, 8).foldLeft((start, session.pendingImage)) {
          case ((current, _), line) =>
            val next       = typedAt(current, codeLines, line = line, text = "x")
            val (drawn, _) = session.draw(next, DamageProducer.forTransition(current, next))
            (next, drawn)
        }

        differingPixels(image, cold(last, scale)) shouldBe empty
      }

    s"Scrolling beside line numbers $how with divider ${divider.configKey} at ${scale}x" should
      "leave the frame a cold draw makes" in {
        val start   = withErrorOnEveryLine(stateWith(divider, LineNumberSide.Both, language))
        val session = Session(scale)
        val _       = session.settle(start)

        val (last, image) = List(1, 2, 5, 4, 0).foldLeft((start, session.pendingImage)) {
          case ((current, _), topLine) =>
            val next       = scrolledTo(current, topLine)
            val (drawn, _) = session.draw(next, DamageProducer.forTransition(current, next))
            (next, drawn)
        }

        differingPixels(image, cold(last, scale)) shouldBe empty
      }

  for divider <- List(LineNumberDivider.Absent, LineNumberDivider.Hairline) do
    s"A diagnostic marker with divider ${divider.configKey}" should "still be drawn in the divider's column" in {
      val state  = stateWith(divider)
      val marked = cold(withErrorOnEveryLine(state))
      val error  = state.persisted.theme.error.foreground.argb & 0xffffff

      val inked = dividerColumns(state, 2.0).flatMap((rect, columns) =>
        for x <- columns; y <- rows(rect, 2.0) if rgb(marked, x, y) == error yield (x, y)
      )
      inked should not be empty
    }
